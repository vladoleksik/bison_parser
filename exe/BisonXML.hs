{-# LANGUAGE OverloadedStrings #-}
module BisonXML
  ( BisonReport(..)
  , BisonState(..)
  , GrammarRule(..)
  , Item(..)
  , Transition(..)
  , TransitionType(..)
  , Reduce(..)
  , parseBisonXML
  ) where

import Data.Text (Text)
import qualified Data.Text as T
import Data.Char (toLower)
import qualified Data.Map.Strict as M
import Text.XML
import Text.XML.Cursor

-- productions
data GrammarRule = GrammarRule
  { ruleNumber :: Int
  , ruleLHS    :: Text
  , ruleRHS    :: [Text]
  } deriving (Show, Eq)

-- Items
data Item = Item
  { itemRule :: Int
  , itemDot  :: Int
  , lookaheads :: [Text]   -- empty if none
  } deriving (Show, Eq)

-- Actions & gotos
data TransitionType = Shift | Goto deriving (Show, Eq)
data Transition = Transition
  { trType :: TransitionType
  , trSymbol :: Text
  , trState :: Int
  } deriving (Show, Eq)

data Reduce = Reduce
  { redSymbol :: Text
  , redRule :: Text
  , redEnabled :: Bool
  } deriving (Show, Eq)

-- State
data BisonState = BisonState
  { stateNumber :: Int
  , items       :: [Item]
  , transitions :: [Transition]
  , reductions :: [Reduce]
  } deriving (Show, Eq)
  
data BisonReport = BisonReport
  { grammarRules :: [GrammarRule]
  , states       :: [BisonState]
  } deriving (Show, Eq)

-- Parse the Bison XML report
parseBisonXML :: FilePath -> IO BisonReport
parseBisonXML file = do
    doc <- Text.XML.readFile def file
    let cursor = fromDocument doc
        rules  = parseGrammarRules cursor
        sts    = cursor $// element "state" &| parseState
    pure $ BisonReport rules sts

parseState :: Cursor -> BisonState
parseState c =
    let sn   = read (T.unpack (T.concat (c $| attribute "number")))
        its  = c $/ element "itemset" &/ element "item" &| parseItem
        trs  = c $// element "transition" &| parseTransition
        reds = c $// element "reduction"  &| parseReduction
    in BisonState sn its trs reds
    
parseItem :: Cursor -> Item
parseItem c =
    let ruleNum = read (T.unpack (T.concat (c $| attribute "rule-number")))
        dotPos  = read (T.unpack (T.concat (c $| attribute "dot")))
        las     = map symbolFromBison
                    (c $/ element "lookaheads" &/ element "symbol" &/ content)
    in Item ruleNum dotPos las

parseTransition :: Cursor -> Transition
parseTransition c =
    let typ = case T.concat $ c $| attribute "type" of
                "shift" -> Shift
                "goto" -> Goto
                other -> error $ "Unknown transition type: " ++ T.unpack other
        sym = symbolFromBison (T.concat $ c $| attribute "symbol")
        st  = read $ T.unpack $ T.concat $ c $| attribute "state"
    in Transition typ sym st

parseReduction :: Cursor -> Reduce
parseReduction c =
    let sym = symbolFromBison (T.concat $ c $| attribute "symbol")
        rule = T.concat $ c $| attribute "rule"
        en  = case T.concat $ c $| attribute "enabled" of
                "true" -> True
                "false" -> False
                _ -> True
    in Reduce sym rule en

parseGrammarRules :: Cursor -> [GrammarRule]
parseGrammarRules cursor =
    cursor
      $/ element "grammar"
      &/ element "rules"
      &/ element "rule"
      &| parseRule

parseRule :: Cursor -> GrammarRule
parseRule c =
    let num = read (T.unpack (T.concat (c $| attribute "number")))
        lhs = symbolFromBison (T.concat $ c $/ element "lhs" &/ content)
        rhs = map symbolFromBison (c $/ element "rhs" &/ element "symbol" &/ content)
    in GrammarRule num lhs rhs
    
symbolFromBison :: T.Text -> T.Text
symbolFromBison s = case s of
    "PLUS"       -> "+"
    "TIMES"      -> "*"
    "LPAREN"     -> "("
    "RPAREN"     -> ")"
    "MINUS"      -> "-"
    "DIV"        -> "/"
    "EQ"         -> "="
    "UNDERSCORE" -> "_"
    "$end"       -> "$"
    "$accept"    -> "$acc"
    _ | T.length s == 1 ->
          s        -- A → a, E → e (if you want)
      | T.all isUpperAlpha s ->
          T.toLower s        -- IDENT → ident (if needed)
      | "TOKEN_" `T.isPrefixOf` s ->
          decodeToken s
      | otherwise ->
          s
          
isUpperAlpha :: Char -> Bool
isUpperAlpha c = c >= 'A' && c <= 'Z'

decodeToken :: T.Text -> T.Text
decodeToken t =
    case reads (T.unpack (T.drop 6 t)) of
        [(n, "")] -> T.singleton (toEnum n)
        _         -> t
