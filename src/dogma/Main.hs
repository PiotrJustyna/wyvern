module Main (main) where

import Chain
import TextParser (parseDiagramText)

main :: IO ()
main = do
  renderText "simple diagram 1" $
    unlines
      [ "1 \"action 1\"",
        "3 \"action 3\"",
        "3 \"action 3\""
      ]
  renderText "simple diagram 2" $
    unlines
      [ "1 \"action 1\"",
        "4 \"question 4\" { 5 \"action 5\" } { 6 \"action 6\" 7 \"question 7\" { 9 \"action 9\" } { 8 \"action 8\" } }"
      ]
  renderText "simple diagram 3" $
    unlines
      [ "1 \"action 1\"",
        "10",
        "2 \"question 2\" { 3 \"action 3\" } { 4 \"action 4\" 10 }",
        "5 \"action 5\""
      ]

renderText :: String -> String -> IO ()
renderText label text = do
  putStrLn "========================="
  putStrLn ("=== " <> label <> " (text): ===")
  putStrLn "========================="
  case parseDiagramText text of
    Left err -> putStrLn ("PARSE ERROR: " <> err)
    Right diagram ->
      case validate diagram of
        Left err -> putStrLn ("VALIDATION ERROR: " <> err)
        Right () -> print diagram
