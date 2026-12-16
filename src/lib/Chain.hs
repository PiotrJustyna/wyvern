module Chain
  ( Chain (..),
    Diagram (..),
    Value (..),
    NoChain (..),
    NonEmpty (..),
    Id,
  )
where

import qualified Data.IntMap.Strict as IntMap
import Data.List (foldl', intercalate, zipWith6)
import Data.List.NonEmpty (NonEmpty (..))

-- | A programmatically assigned identifier.
type Id = Int

-- | A non-empty chain of values.
newtype Chain = Chain (NonEmpty Value)
  deriving (Eq)

-- | A value in a diagram: a terminator ('Start'/'End'), an 'Action', a
-- 'Question' with YES/NO branches, or a 'GammaStart' marker.
data Value
  = Action Id String
  | Start
  | End
  | Question Id String Chain NoChain
  | GammaStart Id
  deriving (Eq)

-- | A question's "no" branch: a non-empty chain of values, optionally
-- terminated by a gamma end (the id in the 'Maybe'). Making the gamma end a
-- separate field rather than a value enforces that it is always last.
data NoChain = NoChain (NonEmpty Value) (Maybe Id)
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
valueSteps (Question i content yes (NoChain noVals mgamma)) =
  [ Step Open "Question" (show i) content,
    Step Open "YES" "" ""
  ]
    ++ chainSteps yes
    ++ [ Step Close "YES" "" "",
         Step Open "NO" "" ""
       ]
    ++ noChainSteps noVals
    ++ [ Step Close "NO" "" "",
         Step Close "Question" "" ""
       ]
    ++ maybe [] gammaEnd mgamma
  where
    gammaEnd g = [Step GammaClose "GammaEnd" (show g) ""]

-- | Flatten a question's "no" branch: just its values. The gamma end (when
-- present) is emitted by 'valueSteps' after the question closes, so the gamma
-- connection spans the entire question.
noChainSteps :: NonEmpty Value -> [Step]
noChainSteps = concatMap valueSteps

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

-- Sizing ----------------------------------------------------------------------

-- | A size in "dogma units": (width, height).
type Size = (Int, Int)

-- | Component-wise addition (a value's own overhead).
addSize :: Size -> Size -> Size
addSize (dw, dh) (w, h) = (w + dw, h + dh)

-- | Horizontal composition (side by side).
beside :: Size -> Size -> Size
beside (w1, h1) (w2, h2) = (w1 + w2, max h1 h2)

-- | Vertical composition (stacked).
above :: Size -> Size -> Size
above (w1, h1) (w2, h2) = (max w1 w2, h1 + h2)

-- | Render a size as @width x height@.
showSize :: Size -> String
showSize (w, h) = show w <> "x" <> show h

-- | How a span composes its children: questions lay branches side by side,
-- everything else stacks vertically.
data Compose = Above | Beside

-- | A stack frame for an open span: its composition rule, accumulated size,
-- and the index of its opening step (for back-filling the size there).
data Frame = Frame
  { frameCompose :: Compose,
    frameSize :: Size,
    frameOpenIndex :: Int
  }

-- | The size shown on each step: a leaf's own size, a question's size on its
-- opening step, and a gamma pair's size on its start.
computeSizes :: [Step] -> [Maybe Size]
computeSizes steps = map (`IntMap.lookup` sizes) [0 .. length steps - 1]
  where
    (_, sizes) = foldl' step' ([Frame Above (0, 0) (-1)], IntMap.empty) (zip [0 ..] steps)

    step' (stack, m) (i, s) = case stepKind s of
      Leaf -> (addTop (1, 1) stack, IntMap.insert i (1, 1) m)
      Open -> (push (if isQuestion s then Beside else Above) i stack, m)
      Close -> closeSpan s stack m
      GammaOpen -> (push Above i stack, m)
      GammaClose ->
        let (f, stack') = pop stack
            size = addSize (1, 1) (frameSize f)
         in (addTop size stack', IntMap.insert (frameOpenIndex f) size m)

    closeSpan s stack m =
      let (f, stack') = pop stack
          size = addSize (if isQuestion s then (0, 1) else (0, 0)) (frameSize f)
          m' = if isQuestion s then IntMap.insert (frameOpenIndex f) size m else m
       in (addTop size stack', m')

    isQuestion s = stepName s == "Question"

    addTop size (f : rest) =
      Frame (frameCompose f) (compose (frameCompose f) (frameSize f) size) (frameOpenIndex f) : rest
    addTop _ [] = []

    push c i stack = Frame c (0, 0) i : stack

    pop (f : rest) = (f, rest)
    pop [] = (Frame Above (0, 0) (-1), [])

    compose Above = above
    compose Beside = beside

-- | Render the traversal as a table.
renderTable :: [Step] -> String
renderTable st = intercalate "\n" (header : separator : rows)
  where
    cells = connections st
    names = map traversalName st
    ids = map stepId st
    sizes = map (maybe "" showSize) (computeSizes st)
    contents = map stepContent st
    indices = [1 .. length st]
    idxCol = max (length "steps") (length (show (length st)))
    connCol = maximum (length "connections" : map length cells)
    nameCol = maximum (length "traversal" : map length names)
    idCol = maximum (length "id" : map length ids)
    sizeCol = maximum (length "size" : map length sizes)
    contentCol = maximum (length "content" : map length contents)
    header = padLeft idxCol "steps" <> sep <> padRight connCol "connections" <> sep <> padRight nameCol "traversal" <> sep <> padRight idCol "id" <> sep <> padRight sizeCol "size" <> sep <> "content"
    separator = replicate idxCol '─' <> "─┼─" <> replicate connCol '─' <> "─┼─" <> replicate nameCol '─' <> "─┼─" <> replicate idCol '─' <> "─┼─" <> replicate sizeCol '─' <> "─┼─" <> replicate contentCol '─'
    rows = zipWith6 row indices cells names ids sizes contents
    row i c n vid sz txt = padLeft idxCol (show i) <> sep <> padRight connCol c <> sep <> padRight nameCol n <> sep <> padRight idCol vid <> sep <> padRight sizeCol sz <> sep <> txt
    sep = " │ "

padLeft :: Int -> String -> String
padLeft n s = replicate (n - length s) ' ' <> s

padRight :: Int -> String -> String
padRight n s = s <> replicate (n - length s) ' '
