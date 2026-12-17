module TextParser (parseDiagramText) where

import Chain
import Data.Char (isSpace)
import Data.List (dropWhileEnd)
import Lexer (Token (..), lexAll, runAlex)

-- | Parse diagram source text into a 'Diagram', auto-adding 'Start' and 'End'
-- terminators around the parsed chain.
--
-- Supported syntax (one value per token stream, whitespace/brace driven):
--
-- * @1 "action 1"@                    — an 'Action' with an id and content
-- * @"action 1"@                      — an 'Action' with content only (no id)
-- * @2 "question 2" { … } { … }@      — a 'Question' (YES branch, then NO branch)
-- * @h1 "headline 1" { … }@          — a 'Headline' (a body chain, optionally
--   ending in a gamma back-edge)
-- * a trailing bare id inside the NO branch or a headline body (e.g. @… 2 }@)
--   — a gamma back-edge to the block with that id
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
bookend (Chain vs) = Chain (Start : vs ++ [End])

parseChain :: [Token] -> Either String (Chain, [Token])
parseChain tokens = do
  (values, rest) <- parseValues tokens
  Right (Chain values, rest)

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
    TokenOCB _ : _ -> parseQuestionOrHeadline s rest
    _ -> let (i, c) = splitAction s in Right (Action i c, rest)
parseValue (TokenSoloIdentifier _ s : _) = Left ("unexpected bare id '" <> s <> "'; a gamma back-edge belongs at the end of a no branch")
parseValue (t : _) = Left ("unexpected token: " <> show t)
parseValue [] = Left "unexpected end of input"

parseQuestionOrHeadline :: String -> [Token] -> Either String (Value, [Token])
parseQuestionOrHeadline actionStr tokens@(TokenOCB _ : _) = do
  (bodyValues, bodyGamma, rest1) <- parseChainWithGamma tokens
  case rest1 of
    TokenOCB _ : _ ->
      -- Two brace groups: a question. The first group is the YES branch, which
      -- must not carry a gamma back-edge.
      case bodyGamma of
        Just g -> Left ("unexpected gamma in yes branch: " <> g)
        Nothing -> do
          (noValues, gammaEnd, rest2) <- parseChainWithGamma rest1
          let (i, c) = splitAction actionStr
          Right (Question i c (Chain bodyValues) (Branch noValues gammaEnd), rest2)
    _ ->
      -- One brace group: a headline.
      let (i, c) = splitAction actionStr
       in Right (Headline i c (Branch bodyValues bodyGamma), rest1)
parseQuestionOrHeadline _ _ = Left "expected '{' after question or headline"

parseChainWithGamma :: [Token] -> Either String ([Value], Maybe Id, [Token])
parseChainWithGamma (TokenOCB _ : rest) = do
  (values, rest') <- parseNoValues rest
  case rest' of
    TokenSoloIdentifier _ s : TokenCCB _ : rest'' -> Right (values, Just s, rest'')
    TokenCCB _ : rest'' -> Right (values, Nothing, rest'')
    t : _ -> Left ("expected '}' after chain: " <> show t)
    [] -> Left "unterminated chain"
parseChainWithGamma (t : _) = Left ("expected '{' for chain: " <> show t)
parseChainWithGamma [] = Left "expected '{' for chain"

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
    TokenOCB _ : _ -> parseQuestionOrHeadline s rest
    _ -> let (i, c) = splitAction s in Right (Action i c, rest)
parseNoValue (t : _) = Left ("unexpected token in no branch: " <> show t)
parseNoValue [] = Left "unexpected end in no branch"

isCloseBrace :: Token -> Bool
isCloseBrace (TokenCCB _) = True
isCloseBrace _ = False

isSoloId :: Token -> Bool
isSoloId (TokenSoloIdentifier _ _) = True
isSoloId _ = False

splitAction :: String -> (Maybe Id, String)
splitAction s =
  let (idPart, rest) = break (== '"') s
      content = takeWhile (/= '"') (drop 1 rest)
      trimmed = trim idPart
   in if null trimmed || trimmed == "#"
        then (Nothing, content)
        else (Just trimmed, content)

trim :: String -> String
trim = dropWhileEnd isSpace . dropWhile isSpace
