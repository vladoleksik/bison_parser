module Main where

import Data.Maybe
import Data.Map (Map)
import qualified Data.Map as Map
import qualified Data.Set as S
import qualified Data.Text as T
import Data.List (intercalate, nub, sort, (\\), isPrefixOf)
import System.IO

import System.Process (readProcess)

import Control.Monad.RWS.Strict
import Control.Monad (when, unless)

import GenBison
import BisonXML

type State = Int
type Symbol = Char
type Frame = (Symbol, State)

type VarStackFrame = [Char]

-- Abstract stack type for Frame frames
newtype Stack = Stack { unStack :: [Frame] }
    deriving (Show)

-- Create an empty stack
empty :: Stack
empty = Stack []  -- Initial frame with bottom symbol and state 0

-- Push a Frame onto the stack
push :: Frame -> Stack -> Stack
push frame (Stack s) = Stack (frame : s)

-- Pop the top element from the stack
pop :: Stack -> Maybe (Stack, Frame)
pop (Stack []) = Nothing
pop (Stack (x:xs)) = Just (Stack xs, x)

popN :: Int -> Stack -> Maybe (Stack, [Frame])
popN 0 stack = Just (stack, [])
popN n stack = do
    (stack', frame) <- pop stack
    (stack'', frames) <- popN (n - 1) stack'
    return (stack'', frame : frames)

-- View the top element without removing it
top :: Stack -> Frame
top (Stack [])    = ('$', 0)
top (Stack (x:_)) = x

-- Check whether the stack is empty
isEmpty :: Stack -> Bool
isEmpty (Stack s) = null s

newtype VarStack = VarStack { unVarStack :: [VarStackFrame] }
    deriving (Show)

-- Create an empty variable stack
emptyV :: VarStack
emptyV = VarStack []

-- Push a VarStackFrame onto the variable stack
pushV :: VarStackFrame -> VarStack -> VarStack
pushV frame (VarStack s) = VarStack (frame : s)

-- Pop the top element from the variable stack
popV :: VarStack -> Maybe (VarStack, VarStackFrame)
popV (VarStack []) = Nothing
popV (VarStack (x:xs)) = Just (VarStack xs, x)

popNV :: Int -> VarStack -> Maybe (VarStack, [VarStackFrame])
popNV 0 stack = Just (stack, [])
popNV n stack = do
    (stack', frame) <- popV stack
    (stack'', frames) <- popNV (n - 1) stack'
    return (stack'', frame : frames)

topV :: VarStack -> VarStackFrame
topV (VarStack [])    = []
topV (VarStack (x:_)) = x

-- Generate new variable name as string and hash of index, modulo n
-- if base is in ['-', '+', '*', '/', '^', '%', '(', ')' etc.], leave it as is
newVarName :: String -> Int -> Int -> String
newVarName base index n =
    if length base == 1 && not (elem (head base) (['a'..'z'] ++ ['A'..'Z']))
    then base
    else base ++ show (digest `mod` n)
    where digest = foldl (\acc c -> acc * 31 + fromEnum c) 7 base + index * 5


-- Model reductions from the grammar
type Substring = [Symbol]
type Production = (Substring, Substring)
type Productions = [Production]
type Reduction = (Substring, Substring)
type Reductions = [Reduction]
type Accept = ()

--type Action = Either State (Either Reduction (Either Accept ()))
data Action = State (Int) | Reduction (Substring, Substring) | Accept deriving (Show, Eq)

-- Build action and goto tables
type ActionTable = Map (State, Symbol) Action

type GotoTable = Map (State, Symbol) State

-- Access entries from goto table
goto :: GotoTable -> State -> Symbol -> Maybe State
goto gt state symbol = Map.lookup (state, symbol) gt


readSymbols :: Handle -> IO [Symbol]
readSymbols h = do
    contents <- hGetLine h
    return (map head (concatMap words (lines contents)))

readStartSymbol :: Handle -> IO Symbol
readStartSymbol h = do
    line <- hGetLine h
    return (head (head (words line)))

readProductions :: Handle -> IO Productions
readProductions h = do
    line <- hGetLine h
    let ws = words line
    case ws of
        [src, dst] -> do
            rest <- readProductions h
            return ((src, dst) : rest)
        _  -> return []

prodToReductions :: Productions -> Reductions
prodToReductions prod = [ (dst, src) | (src, dst) <- prod ]

readActionTable :: Handle -> Reductions -> IO ActionTable
readActionTable h red = do
    line <- hGetLine h
    let entries = words line
    case entries of
        [state, symbol, "d", newState] -> do
            rest <- readActionTable h red
            return (Map.insert (read state, head symbol) (State (read newState)) rest)
        [state, symbol, "r", reduction] -> do
            let (src, dst) = red !! (read reduction - 1)
            rest <- readActionTable h red
            return (Map.insert (read state, head symbol) (Reduction (src, dst)) rest)
        [state, symbol, "acc"] -> do
            rest <- readActionTable h red
            return (Map.insert (read state, head symbol) Accept rest)
        _ -> return (Map.empty)

readGotoTable :: Handle -> IO GotoTable
readGotoTable h = do
    -- Handle end of file case
    eOf <- hIsEOF h
    case eOf of
        True -> return Map.empty
        False -> do
            line <- hGetLine h
            let entries = words line
            case entries of
                [state, symbol, newState] -> do
                    gt <- readGotoTable h
                    return (Map.insert (read state, head symbol) (read newState) gt)
                _ -> return (Map.empty)

-- Normalize character case based on terminal/nonterminal property
renderParser :: BisonReport -> [Symbol] -> BisonReport
renderParser rpt terminals =
    let terminalSet = S.fromList terminals
    in rpt
       { grammarRules = map (normalizeRule terminalSet) (grammarRules rpt)
       , states       = map (normalizeState terminalSet) (states rpt)
       }                

normalizeRule :: S.Set Symbol -> GrammarRule -> GrammarRule
normalizeRule ts r =
    r { ruleRHS = map (normalizeSymbol ts) (ruleRHS r) }
    
normalizeState :: S.Set Symbol -> BisonState -> BisonState
normalizeState ts st =
    st { items       = map (normalizeItem ts) (items st)
       , transitions = map (normalizeTransition ts) (transitions st)
       , reductions  = map (normalizeReduction ts) (reductions st)
       }
       
normalizeItem :: S.Set Symbol -> Item -> Item
normalizeItem ts it =
    it { lookaheads = map (normalizeSymbol ts) (lookaheads it) }
    
normalizeTransition :: S.Set Symbol -> Transition -> Transition
normalizeTransition ts tr =
    tr { trSymbol = normalizeSymbol ts (trSymbol tr) }
    
normalizeReduction :: S.Set Symbol -> Reduce -> Reduce
normalizeReduction ts r =
    r { redSymbol = normalizeSymbol ts (redSymbol r) }

normalizeSymbol :: S.Set Symbol -> T.Text -> T.Text
normalizeSymbol terminalSet s
    | ((T.head . T.toLower) s) `S.member` terminalSet = T.toLower s
    | otherwise                = s

-- Print automaton
printAutomaton :: [Symbol] -> [Symbol] -> BisonReport -> IO ()
printAutomaton ts nts a = do
    printStates a
    printTables ts nts a

printStates :: BisonReport -> IO ()
printStates a = do
    mapM_ (printState a) (states a)
    
printState :: BisonReport -> BisonState -> IO ()
printState rpt st = do
    putStrLn $ "State " ++ show (stateNumber st)
    mapM_ (printItem rpt) (items st)
    putStrLn ""

printItem :: BisonReport -> Item -> IO ()
printItem rpt it = do
    let rule = lookupRule (itemRule it) (grammarRules rpt)
        (before, after) = splitAt (itemDot it) (ruleRHS rule)
        body =
          T.unpack (ruleLHS rule) ++ " → " ++
          unwords (map T.unpack before ++ ["•"] ++ map T.unpack after)
        la = renderLookaheads (lookaheads it)
    putStrLn $ "  [" ++ show (ruleNumber rule) ++ "] " ++ body ++ la
    
lookupRule :: Int -> [GrammarRule] -> GrammarRule
lookupRule n = head . filter ((== n) . ruleNumber)

renderLookaheads :: [T.Text] -> String
renderLookaheads [] = ""
renderLookaheads xs =
    " { " ++ intercalate ", " (map T.unpack xs) ++ " }"
    
type StateNumber = Int

-- Table maps (state, symbol) -> cell content
type ActionTableStructure = Map (StateNumber, T.Text) String
type GotoTableStructure   = Map (StateNumber, T.Text) Int
    
buildTables :: BisonReport -> (ActionTableStructure, GotoTableStructure)
buildTables rpt =
    let act = foldr insertStateAction Map.empty (states rpt)
        got = foldr insertStateGoto   Map.empty (states rpt)
    in (act, got)

insertStateAction :: BisonState -> ActionTableStructure -> ActionTableStructure
insertStateAction st m =
    let m' = foldr insertTransition m (transitions st)
        m'' = foldr insertReduction m' (reductions st)
    in m''
  where
    insertTransition (Transition Shift sym st') acc = Map.insert (stateNumber st, sym) ("d" ++ show st') acc
    insertTransition (Transition Goto _ _) acc       = acc  -- Goto goes in Goto table
    insertReduction (Reduce sym rule True) acc
      | rule == (T.pack "accept") = Map.insert (stateNumber st, sym) "$acc" acc
      | otherwise        = Map.insert (stateNumber st, sym) ("r" ++ (T.unpack rule)) acc
    insertReduction _ acc = acc

insertStateGoto :: BisonState -> GotoTableStructure -> GotoTableStructure
insertStateGoto st m =
    foldr insertGoto m (transitions st)
  where
    insertGoto (Transition Goto sym st') acc = Map.insert (stateNumber st, sym) st' acc
    insertGoto _ acc = acc

printTables :: [Symbol] -> [Symbol] -> BisonReport -> IO ()
printTables ts nts rpt = do
    let (actTbl, gotoTbl) = buildTables rpt

        -- derive terminals and nonterminals
        --rhsSymbols = concatMap ruleRHS (grammarRules rpt)
        --lhsSymbols = map ruleLHS (grammarRules rpt)
        --terminals = map T.head (sort $ nub rhsSymbols \\ lhsSymbols)
        --nonterminals = map T.head (sort $ nub lhsSymbols)
        terminals = ['$'] ++ (sort $ nub ts)
        nonterminals = sort $ nub nts

        statesList = sort [ stateNumber s | s <- states rpt ]

        -- Header
        header = ["State"] ++ map (:[]) terminals ++ map (:[]) nonterminals
    putStrLn $ intercalate "\t" header

    -- Rows
    mapM_ (printRow terminals nonterminals actTbl gotoTbl) statesList
    putStrLn ""
    
printRow :: [Symbol] -> [Symbol] -> ActionTableStructure -> GotoTableStructure -> StateNumber -> IO ()
printRow terminals nonterminals actTbl gotoTbl stNum = do
    let termCells = [ Map.findWithDefault (Map.findWithDefault "" (stNum, T.pack "$default") actTbl) (stNum, T.singleton t) actTbl | t <- terminals ]
        ntCells   = [ maybe "" show (Map.lookup (stNum, T.singleton nt) gotoTbl) | nt <- nonterminals ]
        row = show stNum : termCells ++ ntCells
    putStrLn $ intercalate "\t" row

loadActionTable :: [Symbol] -> [GrammarRule] -> ActionTableStructure -> ActionTable
loadActionTable ts gr actionMap =
    Map.union explicit expandedDefaults
  where
    (defaults, explicits) =
        Map.partitionWithKey (\(_, k) _ -> k == (T.pack "$default")) actionMap

    expandedDefaults :: ActionTable
    expandedDefaults =
        Map.fromList
        [ ((s, t), parseAction gr v)
        | ((s, _), v) <- Map.toList defaults
        , t <- (['$'] ++ (sort $ nub ts))
        ]

    explicit :: ActionTable
    explicit =
        Map.fromList
        [ ((s, (T.head k)), parseAction gr v)
        | ((s, k), v) <- Map.toList explicits
        ]

parseAction :: [GrammarRule] -> String -> Action
parseAction _ "$acc" = Accept
parseAction gr s
    | "d" `isPrefixOf` s = State (read (drop 1 s))
    | "r" `isPrefixOf` s = parseReduction gr (drop 1 s)
    | otherwise = error ("Invalid action: " ++ s)


parseReduction :: [GrammarRule] -> String -> Action
parseReduction gr ruleNo = do
    let n = read ruleNo :: Int
        rule = lookupRule n gr
    Reduction (concat (map T.unpack (ruleRHS rule)), T.unpack (ruleLHS rule))
    
loadGotoTable :: GotoTableStructure -> GotoTable
loadGotoTable gotoMap = 
    Map.fromList
        [ ((s, (T.head k)), v)
       | ((s, k), v) <- Map.toList gotoMap
        ]


-- Automaton
-- Parser configuration
data Config = Config
  { aTbl :: ActionTable
  , gTbl   :: GotoTable
  , nonTerminals :: [Symbol]
  , terminals    :: [Symbol]
  }

-- Parser stack state
data ParserState = ParserState { 
    sStack :: Stack,
    pStack :: VarStack,
    pInput :: [Symbol]
} deriving (Show)

-- Intermediate code writer
type IntermediateCode = [String]

-- RWST
type Parser = RWST Config IntermediateCode ParserState IO

parseStep :: Parser Bool
parseStep = do
    state <- get
    let stack = sStack state
    let input = pInput state
    let st = snd (top stack)
    config <- ask
    let ts = terminals config
    let syms = ts ++ ['$']
    let firstChar = head input
    let terminal = elem firstChar syms
    case terminal of
        True -> do
            let actionTable = aTbl config
            case Map.lookup (st, firstChar) actionTable of
                Just (State newState) -> do
                    let newStack = push (firstChar, newState) stack
                    let newVarStack = if firstChar == '$'
                                      then pStack state
                                      else pushV (newVarName [firstChar] (length input) 41) (pStack state)
                    let newInput = tail input
                    let newPState = state { sStack = newStack, pStack = newVarStack, pInput = newInput }
                    put newPState

                    when (topV newVarStack /= [firstChar] && firstChar /= '$') $
                        tell [topV newVarStack ++ " := " ++ [firstChar] ++ ";"]
                    
                    --tell ["Shift: pushed (" ++ [firstChar] ++ ", " ++ show newState ++ ")"]

                    verdict <- parseStep
                    return verdict
                Just (Reduction (src, dst)) -> do
                    let len = length src
                    let (poppedVStack, vFrames) = fromJust (popNV len (pStack state))
                    let (poppedStack, frames) = fromJust (popN len stack)
                    case frames of
                        _ | map fst (reverse frames) /= src -> do
                            --tell ["Reduction error: expected " ++ show src ++
                            --      ", found " ++ show (map fst (reverse frames))]
                            return False  -- Error in reduction
                        _ -> do
                            let topState = snd (top poppedStack)
                            let gotoTable = gTbl config
                            case Map.lookup (topState, head dst) gotoTable of
                                Just gotoState -> do
                                    let newStack = push (head dst, gotoState) poppedStack

                                    -- Do not change variable name if length of src is 1
                                    let newVarStack = if length src == 1
                                                      then pushV (head vFrames) poppedVStack
                                                      else pushV (newVarName ['t'] (length input) 41) poppedVStack

                                    let newState = state { sStack = newStack, pStack = newVarStack }
                                    put newState

                                    when (topV newVarStack /= unwords (reverse vFrames)) $
                                        tell [topV newVarStack ++ " := " ++
                                            unwords (reverse vFrames) ++ ";"]

                                    --tell ["Reduce: popped " ++ show src ++
                                    --      ", pushed (" ++ [head dst] ++ ", " ++ show gotoState ++ ")"]
                                    
                                    verdict <- parseStep
                                    return verdict
                                Nothing -> do
                                    --tell ["Error in goto table " ++ show (topState, head dst)]
                                    return False  -- Error in goto
                Just Accept -> do
                    tell ["res := " ++ topV (pStack state) ++ ";"]
                    return True  -- Accept
                _ -> do
                    --tell ["Error in action table " ++ show (st, firstChar)]
                    return False  -- Error in action table
        False -> do
            --tell ["Error: non-terminal symbol encountered"]
            return False -- Handle non-terminal case


repl :: Config -> IO ()
repl config = do
    putStrLn "Enter a string to parse:"
    inputStr <- getLine
    let initialState = ParserState { sStack = empty, pStack = emptyV, pInput = inputStr ++ ['$','$'] }
    (result, finalStack, intermediateCode) <-
            runRWST parseStep config initialState
    putStrLn ("Parsing result: " ++ show result)
    putStrLn ""
    if result
    then do
        putStrLn "Intermediate code:"
        mapM_ putStrLn intermediateCode
        putStrLn ""
        repl config
    else
        repl config


main :: IO ()
main = do
    file <- openFile "grammar.txt" ReadMode

    -- Get non-terminals as Char
    nonTerminals <- readSymbols file
    putStrLn ("Non-terminals: " ++ show nonTerminals)

    -- Get terminals as Char
    terminals <- readSymbols file
    putStrLn ("Terminals: " ++ show terminals)

    -- Get start symbol as Char 
    startSymbol <- readStartSymbol file
    putStrLn ("Start symbol: " ++ show startSymbol)

    _ <- hGetLine file  -- skip a line
    productions <- readProductions file
    putStrLn ("Productions: " ++ show productions)

    let reductions = prodToReductions productions
    putStrLn ("Reductions: " ++ show reductions)
    
    let bisonGrammar = bisonFromProductions startSymbol productions
    writeFile "grammar.y" bisonGrammar
    
    --out <- readProcess "bison" ["--version"] ""
    --putStrLn out
    
    out <- readProcess "bison" ["--report=all", "--xml", "--report-file=table.rep", "grammar.y"] ""
    putStrLn out
    
    report <- parseBisonXML "grammar.xml"
    --print states
    let parser = renderParser report terminals
    
    printAutomaton terminals nonTerminals parser
    
    --print parser
    
    let rules = grammarRules parser
    
    let (aTbl, gTbl) = buildTables parser
    
    let actTbl = loadActionTable terminals rules aTbl
    
    --putStrLn ("Action Table: " ++ show actTbl)
    --putStrLn ""
    
    let gtTbl = loadGotoTable gTbl
    
    --putStrLn ("Goto Table: " ++ show gtTbl)
    --putStrLn ""
    putStrLn ""

    --actionTable <- readActionTable file reductions
    --putStrLn ("Action Table: " ++ show actionTable)

    --gotoTable <- readGotoTable file
    --putStrLn ("Goto Table: " ++ show gotoTable)

    --print (goto gotoTable 0 'E')

    let cfg = Config
            { aTbl = actTbl
            , gTbl = gtTbl
            , nonTerminals = nonTerminals
            , terminals = terminals
            }

    -- Read strings to parse from the keyboard
    repl cfg

    hClose file
