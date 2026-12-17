module TextParser (parseDiagramText) where

import Chain
import Data.Char (isSpace)
import Data.List (dropWhileEnd)
import Lexer (Token (..), lexAll, runAlex)
import Text.Read (readMaybe)

-- | Parse diagram source text into a 'Diagram', auto-adding 'Start' and 'End'
-- terminators around the parsed chain.
--
-- Supported syntax (one value per token stream, whitespace/brace driven):
--
-- * @1 "action 1"@                    — an 'Action' with a numeric id and content
-- * @"action 1"@                      — an 'Action' with content only (no id)
-- * @2 "question 2" { … } { … }@      — a 'Question' (YES branch, then NO branch)
-- * a trailing bare id inside the NO branch (e.g. @… 2 }@) — a gamma back-edge
--   to the block with that id
parseDiagramText :: String -> Either String Diagram
parseDiagramText input = do
  tokens <- runAlex input lexAll
  parseDiagram tokens

parseDiagram :: [Token] -> Either String Diagram
parseDiagram tokens = do
  (chain, rest) <- parseChain tokens
  case rest of
    [] -> Right (Diagram (bookend chain))
    t : _ -> Left ("unexpected trailing input: " <> show t)

bookend :: Chain -> Chain
bookend (Chain (v :| vs)) = Chain (Start :| (v : vs <> [End]))

parseChain :: [Token] -> Either String (Chain, [Token])
parseChain tokens = do
  (values, rest) <- parseValues tokens
  case values of
    [] -> Left "empty chain"
    v : vs -> Right (Chain (v :| vs), rest)

parseValues :: [Token] -> Either String ([Value], [Token])
parseValues (t : rest)
  | isCloseBrace t = Right ([], t : rest)
  | otherwise = do
      (v, rest') <- parseValue (t : rest)
      (vs, rest'') <- parseValues rest'
      Right (v : vs, rest'')
parseValues [] = Right ([], [])

parseValue :: [Token] -> Either String (Value, [Token])
parseValue (TokenAction _ s : rest) =
  case rest of
    TokenOCB _ : _ -> parseQuestion s rest
    _ -> do
      (i, c) <- splitAction s
      Right (Action i c, rest)
parseValue (TokenSoloIdentifier _ s : _) = Left ("unexpected bare id '" <> s <> "'; a gamma back-edge belongs at the end of a no branch")
parseValue (t : _) = Left ("unexpected token: " <> show t)
parseValue [] = Left "unexpected end of input"

parseQuestion :: String -> [Token] -> Either String (Value, [Token])
parseQuestion actionStr (TokenOCB _ : rest) = do
  (yes, rest1) <- parseChain rest
  rest2 <- expectCloseBrace rest1
  (noValues, gammaEnd, rest3) <- parseNoChain rest2
  (i, c) <- splitAction actionStr
  Right (Question i c yes (NoChain noValues gammaEnd), rest3)
parseQuestion _ _ = Left "expected '{' after question"

expectCloseBrace :: [Token] -> Either String [Token]
expectCloseBrace (TokenCCB _ : rest) = Right rest
expectCloseBrace (t : _) = Left ("expected '}' but got: " <> show t)
expectCloseBrace [] = Left "expected '}' but reached end of input"

parseNoChain :: [Token] -> Either String (NonEmpty Value, Maybe Id, [Token])
parseNoChain (TokenOCB _ : rest) = do
  (values, rest') <- parseNoValues rest
  case values of
    [] -> Left "empty no branch"
    v : vs -> case rest' of
      TokenSoloIdentifier _ s : TokenCCB _ : rest'' -> do
        i <- readId s
        Right (v :| vs, Just i, rest'')
      TokenCCB _ : rest'' -> Right (v :| vs, Nothing, rest'')
      t : _ -> Left ("expected '}' after no branch: " <> show t)
      [] -> Left "unterminated no branch"
parseNoChain (t : _) = Left ("expected '{' for no branch: " <> show t)
parseNoChain [] = Left "expected '{' for no branch"

parseNoValues :: [Token] -> Either String ([Value], [Token])
parseNoValues (t : rest)
  | isCloseBrace t || isSoloId t = Right ([], t : rest)
  | otherwise = do
      (v, rest') <- parseNoValue (t : rest)
      (vs, rest'') <- parseNoValues rest'
      Right (v : vs, rest'')
parseNoValues [] = Right ([], [])

parseNoValue :: [Token] -> Either String (Value, [Token])
parseNoValue (TokenAction _ s : rest) =
  case rest of
    TokenOCB _ : _ -> parseQuestion s rest
    _ -> do
      (i, c) <- splitAction s
      Right (Action i c, rest)
parseNoValue (t : _) = Left ("unexpected token in no branch: " <> show t)
parseNoValue [] = Left "unexpected end in no branch"

isCloseBrace :: Token -> Bool
isCloseBrace (TokenCCB _) = True
isCloseBrace _ = False

isSoloId :: Token -> Bool
isSoloId (TokenSoloIdentifier _ _) = True
isSoloId _ = False

splitAction :: String -> Either String (Maybe Id, String)
splitAction s =
  let (idPart, rest) = break (== '"') s
      content = takeWhile (/= '"') (drop 1 rest)
      trimmed = trim idPart
   in if null trimmed || trimmed == "#"
        then Right (Nothing, content)
        else case readMaybe trimmed of
          Just i -> Right (Just i, content)
          Nothing -> Left ("expected a numeric id in action: " <> s)

readId :: String -> Either String Id
readId s = case readMaybe s of
  Just i -> Right i
  Nothing -> Left ("expected a numeric id but got: " <> s)

trim :: String -> String
trim = dropWhileEnd isSpace . dropWhile isSpace
