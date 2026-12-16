module Main (main) where

import Chain

simpleDiagram1 :: Diagram
simpleDiagram1 = Diagram . Chain $ Start :| [Action 1 "action 1", Action 3 "action 3", Action 3 "action 3", End]

-- simpleDiagram2 :: Diagram
-- simpleDiagram2 = Diagram . Chain $ Start :| [Action 1 "action 1", Action 3 "action 3", Action 3 "action 3", question4, End]
--   where
--     yesBranch7 = Chain (Action 9 "action 9" :| [])
--     noBranch7 = NoChain (Action 8 "action 8" :| []) Nothing
--     question7 = Question 7 "question 7" yesBranch7 noBranch7
--     yesBranch4 = Chain (Action 5 "action 5" :| [])
--     noBranch4 = NoChain (Action 6 "action 6" :| [question7]) Nothing
--     question4 = Question 4 "question 4" yesBranch4 noBranch4

simpleDiagram2 :: Diagram
simpleDiagram2 = Diagram . Chain $ Start :| [Action 1 "action 1", question2, Action 5 "action 5", End]
  where
    yesBranch = Chain (GammaStart 10 :| [Action 3 "action 3"])
    noBranch = NoChain (Action 4 "action 4" :| []) (Just 10)
    question2 = Question 2 "question 2" yesBranch noBranch

simpleDiagram3 :: Diagram
simpleDiagram3 = Diagram . Chain $ Start :| [Action 1 "action 1", GammaStart 10, question2, Action 5 "action 5", End]
  where
    yesBranch = Chain (Action 3 "action 3" :| [])
    noBranch = NoChain (Action 4 "action 4" :| []) (Just 10)
    question2 = Question 2 "question 2" yesBranch noBranch

-- simpleDiagram3 = Diagram . Chain $ Start :| [Action 1 "action 1", Action 3 "action 3", Action 3 "action 3", question4, End]
--   where
--     yesBranch7 = Chain (Action 9 "action 9" :| [])
--     noBranch7 = NoChain (GammaStart 20 :| [Action 8 "action 8"]) (Just 20)
--     question7 = Question 7 "question 7" yesBranch7 noBranch7
--     yesBranch4 = Chain (Action 5 "action 5" :| [])
--     noBranch4 = NoChain (GammaStart 10 :| [Action 6 "action 6", question7]) (Just 10)
--     question4 = Question 4 "question 4" yesBranch4 noBranch4

main :: IO ()
main = do
  renderDiagram "simple diagram 1" simpleDiagram1
  renderDiagram "simple diagram 2" simpleDiagram2
  renderDiagram "simple diagram 3" simpleDiagram3

renderDiagram :: String -> Diagram -> IO ()
renderDiagram label diagram = do
  putStrLn "========================="
  putStrLn ("=== " <> label <> ": ===")
  putStrLn "========================="
  case validate diagram of
    Left err -> putStrLn ("ERROR: " <> err)
    Right () -> print diagram
