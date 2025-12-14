-- Save as GenBison.hs and run with: runghc GenBison.hs
{-# LANGUAGE OverloadedStrings #-}
module GenBison (bisonFromProductions) where

import Data.Char (isAlphaNum, toUpper, ord)
import Data.List (intercalate, nub)
import qualified Data.Map.Strict as M
import qualified Data.Set as S

type State = Int
type Symbol = Char
type Frame = (Symbol, State)

-- Grammar types
type Substring = [Symbol]
type Production = (Substring, Substring)
type Productions = [Production]

-- Generate a bison .y file from a start symbol and productions
bisonFromProductions :: Symbol -> Productions -> String
bisonFromProductions start prods =
  let
    -- gather nonterminals: the set of single-char LHS symbols
    lhsSymbols :: [Symbol]
    lhsSymbols = nub [ c | (lhs, _) <- prods, c <- lhs ]  -- assumes single-char lhs items

    nonterminals :: S.Set Symbol
    nonterminals = S.fromList lhsSymbols

    -- gather all symbols that appear in RHSs
    rhsSymbols :: [Symbol]
    rhsSymbols = nub [ c | (_, rhs) <- prods, c <- rhs ]

    -- terminals are rhs symbols that are not nonterminals
    terminals :: [Symbol]
    terminals = filter (\c -> not (S.member c nonterminals)) rhsSymbols

    -- create human-readable nonterminal name (here just the char as String)
    ntName :: Symbol -> String
    ntName c = [c]

    -- map a terminal char to a token name
    tokenName :: Symbol -> String
    tokenName c = case c of
      '+' -> "PLUS"
      '*' -> "TIMES"
      '(' -> "LPAREN"
      ')' -> "RPAREN"
      '-' -> "MINUS"
      '/' -> "DIV"
      '=' -> "EQ"
      '_' -> "UNDERSCORE"
      _ | isAlphaNum c -> [toUpper c]
        | otherwise -> "TOKEN_" ++ show (ord c)

    -- grouped productions by LHS (single-char)
    prodMap :: M.Map Symbol [[Symbol]]
    prodMap = M.fromListWith (++) [ (head lhs, [rhs]) | (lhs, rhs) <- prods, not (null lhs) ]

    -- render one RHS as a sequence of names
    renderRhs :: [Symbol] -> String
    renderRhs rhs = unwords $ map (\c -> if S.member c nonterminals then ntName c else tokenName c) rhs

    -- render productions for a given nonterminal
    renderRulesFor :: Symbol -> [String]
    renderRulesFor nt =
      case M.lookup nt prodMap of
        Nothing -> []
        Just rhss -> let rendered = map renderRhs rhss
                         first:rest = rendered
                     in (ntName nt ++ ": " ++ first) : [ " | " ++ r | r <- rest ] ++ [" ;"]

    header :: String
    header = unlines
      [ "%define lr.type lalr"
      , ""
      , "%start " ++ ntName start
      , ""
      , unlines (map ("%token " ++) (map tokenName terminals))
      , "%%"
      , ""
      ]

    body :: String
    body = unlines $ concatMap renderRulesFor lhsSymbols

    footer :: String
    footer = "\n%%\n"
  in header ++ body ++ footer

-- Example usage (productions similar to your example)
exampleProductions :: Productions
exampleProductions =
  [ ("E", "E+T")
  , ("E", "T")
  , ("T", "T*F")
  , ("T", "F")
  , ("F", "(E)")
  , ("F", "A")
  ]

main :: IO ()
main = putStrLn (bisonFromProductions 'E' exampleProductions)

