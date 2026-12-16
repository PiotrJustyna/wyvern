module Chain
  ( Chain (..),
    Diagram (..),
    Value (..),
    NoChain (..),
    NonEmpty (..),
    Id,
    validate,
  )
where

import Data.List (intercalate, zipWith7)
import Data.List.NonEmpty (NonEmpty (..), toList)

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

-- | Show a diagram as a titled table: a header with the diagram's total size,
-- then step index, connection lines, traversal name, id, origin, size, and
-- content.
instance Show Diagram where
  show d = renderTable "Diagram" sz ps
    where
      (ps, sz) = layoutDiagram d

instance Show Chain where
  show c = renderTable "Chain" sz ps
    where
      (ps, sz) = layoutChainSteps c

instance Show Value where
  show v = renderTable "Value" sz ps
    where
      (ps, sz) = layoutValueSteps v

-- | The kind of a traversal step: an atomic value, the opening/closing of a
-- question span, or the opening/closing of a gamma connection.
data StepKind = Leaf | Open | Close | GammaOpen | GammaClose

-- | A step in the traversal: its kind, the value's constructor name (or the
-- YES/NO branch label), its id (when present), and its content (when present).
data Step = Step
  { stepKind :: StepKind,
    stepName :: String,
    stepId :: Maybe Id,
    stepContent :: String
  }

-- Sizing and positioning ------------------------------------------------------

-- | A size in "dogma units": (width, height).
type Size = (Int, Int)

-- | An origin on the 2d plane, measured from the top-left corner.
type Origin = (Int, Int)

-- | A traversal step together with, for value steps, its origin and size.
-- Traversal markers (YES/NO and span brackets) carry nothing.
data Positioned = Positioned
  { pStep :: Step,
    pValue :: Maybe (Origin, Size)
  }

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

-- | Render an origin as @(x,y)@.
showOrigin :: Origin -> String
showOrigin (x, y) = "(" <> show x <> "," <> show y <> ")"

-- | Lay out a diagram into positioned steps and its total size.
layoutDiagram :: Diagram -> ([Positioned], Size)
layoutDiagram (Diagram c) = (ps, sz)
  where
    (ps, sz, _) = layoutChain (0, 0) [] c

-- | Lay out a chain into positioned steps and its size (used by 'Show').
layoutChainSteps :: Chain -> ([Positioned], Size)
layoutChainSteps c = (ps, sz)
  where
    (ps, sz, _) = layoutChain (0, 0) [] c

-- | Lay out a single value into positioned steps and its size (used by 'Show').
layoutValueSteps :: Value -> ([Positioned], Size)
layoutValueSteps v = (ps, sz)
  where
    (ps, sz, _) = layoutValue (0, 0) [] v

-- | Lay out a chain vertically, returning positioned steps and its size.
layoutChain :: Origin -> [Id] -> Chain -> ([Positioned], Size, [Id])
layoutChain origin gammas (Chain (v :| vs)) = (ps, sz, gammas')
  where
    (ps, sz, gammas', _) = layoutValues origin gammas (v : vs)

-- | Lay out values vertically. Consumes values until the innermost open gamma
-- connection (if any) is closed, so a gamma wraps exactly the values between
-- its start and its end. Returns the positioned steps, the size of the consumed
-- values, the updated gamma stack, and any unconsumed values.
layoutValues :: Origin -> [Id] -> [Value] -> ([Positioned], Size, [Id], [Value])
layoutValues _ gammas [] = ([], (0, 0), gammas, [])
layoutValues (x, y) gammas (v : vs) =
  case v of
    GammaStart i -> layoutGamma (x, y) i gammas vs
    _ ->
      let (ps, sz, gammas') = layoutValue (x, y) gammas v
       in if gammaClosed gammas gammas'
            then (ps, sz, gammas', vs)
            else
              let (ps', sz', gammas'', rest) = layoutValues (x, y + snd sz) gammas' vs
               in (ps ++ ps', above sz sz', gammas'', rest)

-- | Lay out a gamma connection: it opens at the given origin and wraps the
-- following values until the matching gamma end closes it. Its content is laid
-- out directly beneath the opening (one unit down for the top padding); the
-- connection's own size pads the content by one unit on the right and one unit
-- on top.
layoutGamma :: Origin -> Id -> [Id] -> [Value] -> ([Positioned], Size, [Id], [Value])
layoutGamma (x, y) i gammas vs =
  (openG : innerPs ++ outerPs, above gammaSize outerSize, gammasFinal, restFinal)
  where
    (innerPs, innerSize, gammasAfter, rest) = layoutValues (x, y + 1) (i : gammas) vs
    gammaSize = addSize (1, 1) innerSize
    openG = Positioned (Step GammaOpen "GammaStart" (Just i) "") (Just ((x, y), gammaSize))
    (outerPs, outerSize, gammasFinal, restFinal) = layoutValues (x, y + snd gammaSize) gammasAfter rest

-- | Lay out a single value (a leaf or a question).
layoutValue :: Origin -> [Id] -> Value -> ([Positioned], Size, [Id])
layoutValue (x, y) gammas (Action i content) = ([leaf (Step Leaf "Action" (Just i) content) (x, y)], (1, 1), gammas)
layoutValue (x, y) gammas Start = ([leaf (Step Leaf "Start" Nothing "") (x, y)], (1, 1), gammas)
layoutValue (x, y) gammas End = ([leaf (Step Leaf "End" Nothing "") (x, y)], (1, 1), gammas)
layoutValue (x, y) gammas (GammaStart i) = ([leaf (Step GammaOpen "GammaStart" (Just i) "") (x, y)], (1, 1), gammas)
layoutValue (x, y) gammas (Question i content yes (NoChain noVals mgamma)) =
  layoutQuestion (x, y) gammas i content yes noVals mgamma

-- | Lay out a question: its YES branch on the left, its NO branch on the
-- right, both beneath the question header. A gamma end (when present) closes
-- the innermost gamma connection after the question itself closes.
layoutQuestion :: Origin -> [Id] -> Id -> String -> Chain -> NonEmpty Value -> Maybe Id -> ([Positioned], Size, [Id])
layoutQuestion (x, y) gammas i content yes noVals mgamma =
  ( openQ : openYes : yesPs ++ [closeYes, openNo] ++ noPs ++ [closeNo, closeQ] ++ gammaEndPs,
    qSize,
    gammasAfter
  )
  where
    (yesPs, yesSize, gammas1) = layoutChain (x, y + 1) gammas yes
    (noPs, noSize, gammas2, _) = layoutValues (x + fst yesSize, y + 1) gammas1 (toList noVals)
    qSize = addSize (0, 1) (beside yesSize noSize)
    openQ = Positioned (Step Open "Question" (Just i) content) (Just ((x, y), qSize))
    openYes = marker (Step Open "YES" Nothing "")
    closeYes = marker (Step Close "YES" Nothing "")
    openNo = marker (Step Open "NO" Nothing "")
    closeNo = marker (Step Close "NO" Nothing "")
    closeQ = marker (Step Close "Question" Nothing "")
    (gammaEndPs, gammasAfter) = case mgamma of
      Nothing -> ([], gammas2)
      Just g -> ([marker (Step GammaClose "GammaEnd" (Just g) "")], popGamma g gammas2)

-- | A positioned value step (an atomic value with its 1x1 size).
leaf :: Step -> Origin -> Positioned
leaf s (x, y) = Positioned s (Just ((x, y), (1, 1)))

-- | A positioned traversal marker (no origin or size).
marker :: Step -> Positioned
marker s = Positioned s Nothing

-- | Did processing a value close the innermost open gamma connection?
gammaClosed :: [Id] -> [Id] -> Bool
gammaClosed gammas gammas' = length gammas' < length gammas

-- | Pop the innermost open gamma connection. The happy path is assumed: the
-- id always matches the top of the stack.
popGamma :: Id -> [Id] -> [Id]
popGamma _ (_ : rest) = rest
popGamma _ [] = []

-- Validation -------------------------------------------------------------------

-- | An open connection on the traversal stack.
data Frame
  = FrameQuestion
  | FrameYes
  | FrameNo
  | FrameGamma Id
  deriving (Eq, Show)

-- | Describe a frame for error messages.
describeFrame :: Frame -> String
describeFrame FrameQuestion = "Question"
describeFrame FrameYes = "YES"
describeFrame FrameNo = "NO"
describeFrame (FrameGamma i) = "Gamma " <> show i

-- | The frame an 'Open' or 'Close' step names.
frameFor :: Step -> Frame
frameFor s = case stepName s of
  "YES" -> FrameYes
  "NO" -> FrameNo
  _ -> FrameQuestion

-- | Pop the top of the stack, requiring it to match the expected frame.
popMatching :: [Frame] -> Frame -> Either String [Frame]
popMatching (top : rest) expected
  | top == expected = Right rest
  | otherwise = Left ("cannot close " <> describeFrame expected <> "; " <> describeFrame top <> " is still open")
popMatching [] expected = Left ("cannot close " <> describeFrame expected <> "; nothing is open")

-- | Validate a diagram's traversal, returning the first error found.
validate :: Diagram -> Either String ()
validate = validateSteps . map pStep . fst . layoutDiagram

-- | Validate a flat traversal: every close must match the innermost open
-- connection, and every connection must be closed by the end. Linear time.
validateSteps :: [Step] -> Either String ()
validateSteps = go [] 1
  where
    go stack _ [] =
      case stack of
        [] -> Right ()
        f : _ -> Left ("unclosed connection: " <> describeFrame f)
    go stack n (s : rest) =
      case stepKind s of
        Leaf -> go stack (n + 1) rest
        Open -> go (frameFor s : stack) (n + 1) rest
        GammaOpen -> pushGamma stack n s rest
        Close -> expect stack n (frameFor s) rest
        GammaClose -> closeGamma stack n s rest

    pushGamma stack n s rest =
      case stepId s of
        Just i -> go (FrameGamma i : stack) (n + 1) rest
        Nothing -> Left ("step " <> show n <> ": GammaStart has no id")

    closeGamma stack n s rest =
      case stepId s of
        Just i -> expect stack n (FrameGamma i) rest
        Nothing -> Left ("step " <> show n <> ": GammaEnd has no id")

    expect stack n frame rest =
      case popMatching stack frame of
        Left msg -> Left ("step " <> show n <> ": " <> msg)
        Right stack' -> go stack' (n + 1) rest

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

-- | Render the traversal as a titled table: a boxed header with the total
-- size, then the column table.
renderTable :: String -> Size -> [Positioned] -> String
renderTable title total ps = intercalate "\n" (boxedHeader <> (header : separator : rows))
  where
    st = map pStep ps
    titleLine = title <> " " <> showSize total
    boxedHeader = box (length separator) titleLine
    cells = connections st
    names = map traversalName st
    ids = map (maybe "" show . stepId) st
    origins = map (maybe "" showOrigin . fmap fst . pValue) ps
    sizes = map (maybe "" showSize . fmap snd . pValue) ps
    contents = map stepContent st
    indices = [1 .. length st]
    idxCol = max (length "steps") (length (show (length st)))
    connCol = maximum (length "connections" : map length cells)
    nameCol = maximum (length "traversal" : map length names)
    idCol = maximum (length "id" : map length ids)
    originCol = maximum (length "origin" : map length origins)
    sizeCol = maximum (length "size" : map length sizes)
    contentCol = maximum (length "content" : map length contents)
    header = padLeft idxCol "steps" <> sep <> padRight connCol "connections" <> sep <> padRight nameCol "traversal" <> sep <> padRight idCol "id" <> sep <> padRight originCol "origin" <> sep <> padRight sizeCol "size" <> sep <> "content"
    separator = replicate idxCol '─' <> "─┼─" <> replicate connCol '─' <> "─┼─" <> replicate nameCol '─' <> "─┼─" <> replicate idCol '─' <> "─┼─" <> replicate originCol '─' <> "─┼─" <> replicate sizeCol '─' <> "─┼─" <> replicate contentCol '─'
    rows = zipWith7 row indices cells names ids origins sizes contents
    row i c n vid o sz txt = padLeft idxCol (show i) <> sep <> padRight connCol c <> sep <> padRight nameCol n <> sep <> padRight idCol vid <> sep <> padRight originCol o <> sep <> padRight sizeCol sz <> sep <> txt
    sep = " │ "

-- | Draw a boxed header of the given total width.
box :: Int -> String -> [String]
box w s =
  [ "┌" <> replicate (w - 2) '─' <> "┐",
    "│ " <> center (w - 4) s <> " │",
    "└" <> replicate (w - 2) '─' <> "┘"
  ]

-- | Center a string in a field of the given width.
center :: Int -> String -> String
center w s =
  let gap = w - length s
      l = gap `div` 2
      r = gap - l
   in replicate l ' ' <> s <> replicate r ' '

padLeft :: Int -> String -> String
padLeft n s = replicate (n - length s) ' ' <> s

padRight :: Int -> String -> String
padRight n s = s <> replicate (n - length s) ' '
