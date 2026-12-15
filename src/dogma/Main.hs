module Main (main) where

import Chain

-- | A small diagram exercising every value kind, used to show the linear
-- traversal.
sample :: Diagram
sample = Diagram . Chain $ Start :| [Action 1 "start", question, Action 3 "end", End]
  where
    question = Question 2 "is it raining?" yesBranch noBranch
    yesBranch = Chain (Action 4 "take umbrella" :| [])
    noBranch = Chain (Action 5 "leave umbrella" :| [])

main :: IO ()
main = print sample
