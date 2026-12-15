module Chain
  ( Chain (..),
    Diagram (..),
    Value (..),
    NonEmpty (..),
    Id,
  )
where

import Data.List (intercalate, zipWith5)
import Data.List.NonEmpty (NonEmpty (..))

-- | A programmatically assigned identifier.
type Id = Int

-- | A non-empty chain of values.
newtype Chain = Chain (NonEmpty Value)
  deriving (Eq)

-- | A value in a diagram: a terminator ('Start'/'End'), an 'Action', a
-- 'Question' with YES/NO branches, or a gamma connection marker
-- ('GammaStart'/'GammaEnd', matched by shared id).
data Value
  = Action Id String
  | Start
  | End
  | Question Id String Chain Chain
  | GammaStart Id
  | GammaEnd Id
  deriving (Eq)

-- | A diagram: the outermost chain.
newtype Diagram = Diagram Chain
  deriving (Eq)

-- | Show a diagram as a table: step index, connection lines, traversal name,
-- id, and content.
instance Show Diagram where
  show = renderTable . steps

instance Show Chain where
  show = renderTable . chainSteps

instance Show Value where
  show = renderTable . valueSteps

-- | The kind of a traversal step: an atomic value, the opening/closing of a
-- question span, or the opening/closing of a gamma connection.
data StepKind = Leaf | Open | Close | GammaOpen | GammaClose

-- | A step in the traversal: its kind, the value's constructor name (or the
-- YES/NO branch label), its id (when present), and its content (when present).
data Step = Step
  { stepKind :: StepKind,
    stepName :: String,
    stepId :: String,
    stepContent :: String
  }

-- | Flatten a diagram into its linear traversal: one step per line, in the
-- order the diagram is traversed (a question's YES branch before its NO
-- branch).
steps :: Diagram -> [Step]
steps (Diagram c) = chainSteps c

chainSteps :: Chain -> [Step]
chainSteps (Chain (v :| vs)) = concatMap valueSteps (v : vs)

valueSteps :: Value -> [Step]
valueSteps (Action i content) = [Step Leaf "Action" (show i) content]
valueSteps Start = [Step Leaf "Start" "" ""]
valueSteps End = [Step Leaf "End" "" ""]
valueSteps (GammaStart i) = [Step GammaOpen "GammaStart" (show i) ""]
valueSteps (GammaEnd i) = [Step GammaClose "GammaEnd" (show i) ""]
valueSteps (Question i content yes no) =
  [ Step Open "Question" (show i) content,
    Step Open "YES" "" ""
  ]
    ++ chainSteps yes
    ++ [ Step Close "YES" "" "",
         Step Open "NO" "" ""
       ]
    ++ chainSteps no
    ++ [ Step Close "NO" "" "",
         Step Close "Question" "" ""
       ]

-- | The traversal name: the constructor name, prefixed with a rightward arrow
-- on opening and a leftward arrow on closing for values that span multiple
-- steps.
traversalName :: Step -> String
traversalName s =
  case stepKind s of
    Leaf -> stepName s
    Open -> "⟶ " <> stepName s
    Close -> "⟵ " <> stepName s
    GammaOpen -> stepName s
    GammaClose -> stepName s

-- | The connection column for each step: a dot for atomic steps, and a
-- vertical span (with corners) for nested values.
connections :: [Step] -> [String]
connections = go 0
  where
    go _ [] = []
    go d (s : rest) = cell d (stepKind s) : go (next d (stepKind s)) rest
    next d Open = d + 1
    next d GammaOpen = d + 1
    next d Close = d - 1
    next d GammaClose = d - 1
    next d Leaf = d

cell :: Int -> StepKind -> String
cell d k = intercalate " " (glyphs d k)

glyphs :: Int -> StepKind -> [String]
glyphs d Leaf = replicate d "│" <> ["•"]
glyphs d Open = replicate d "│" <> ["┌"]
glyphs d GammaOpen = replicate d "│" <> ["┌"]
glyphs d Close = replicate (d - 1) "│" <> ["└"]
glyphs d GammaClose = replicate (d - 1) "│" <> ["└"]

-- | Render the traversal as a table.
renderTable :: [Step] -> String
renderTable st = intercalate "\n" (header : separator : rows)
  where
    cells = connections st
    names = map traversalName st
    ids = map stepId st
    contents = map stepContent st
    indices = [1 .. length st]
    idxCol = max (length "steps") (length (show (length st)))
    connCol = maximum (length "connections" : map length cells)
    nameCol = maximum (length "traversal" : map length names)
    idCol = maximum (length "id" : map length ids)
    contentCol = maximum (length "content" : map length contents)
    header = padLeft idxCol "steps" <> sep <> padRight connCol "connections" <> sep <> padRight nameCol "traversal" <> sep <> padRight idCol "id" <> sep <> "content"
    separator = replicate idxCol '─' <> "─┼─" <> replicate connCol '─' <> "─┼─" <> replicate nameCol '─' <> "─┼─" <> replicate idCol '─' <> "─┼─" <> replicate contentCol '─'
    rows = zipWith5 row indices cells names ids contents
    row i c n vid txt = padLeft idxCol (show i) <> sep <> padRight connCol c <> sep <> padRight nameCol n <> sep <> padRight idCol vid <> sep <> txt
    sep = " │ "

padLeft :: Int -> String -> String
padLeft n s = replicate (n - length s) ' ' <> s

padRight :: Int -> String -> String
padRight n s = s <> replicate (n - length s) ' '
