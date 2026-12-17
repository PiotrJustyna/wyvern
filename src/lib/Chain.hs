module Chain
  ( Chain (..),
    Diagram (..),
    Value (..),
    Branch (..),
    Id,
    Origin,
    Size,
    StepKind (..),
    Step (..),
    Positioned (..),
    layoutDiagram,
    layoutChainTop,
    layoutValueTop,
    validate,
  )
where

import qualified Data.Map.Strict as Map
import qualified Data.Set as Set

-- | A user-defined identifier (alphanumeric, backwards-compatible with existing
-- diagrams).
type Id = String

-- | A chain of values (possibly empty).
newtype Chain = Chain [Value]
  deriving (Eq)

-- | A value in a diagram: a terminator ('Start'/'End'), an 'Action', a
-- 'Question' with YES/NO branches, or a 'Headline' wrapping a body branch.
data Value
  = Action (Maybe Id) String
  | Start
  | End
  | Question (Maybe Id) String Chain Branch
  | Headline (Maybe Id) String Branch
  deriving (Eq)

-- | A branch: a chain of values (possibly empty), optionally ending in a link
-- to another block. The 'Maybe Id' is the id of the block the branch links to
-- (a gamma back-edge for a question, or a headline reference for a headline).
data Branch = Branch [Value] (Maybe Id)
  deriving (Eq)

-- | A diagram: the outermost chain.
newtype Diagram = Diagram Chain
  deriving (Eq)

-- | The kind of a traversal step: an atomic value, the opening/closing of a
-- question/headline span, a gamma back-edge marker, or a headline reference.
data StepKind = Leaf | Open | Close | Gamma | Reference
  deriving (Eq)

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
-- Traversal markers (YES/NO and span brackets, gamma back-edges) carry nothing.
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

-- | The size added to a value per incoming gamma connection. Programmable:
-- change this value (or later thread it as a parameter) to adjust the shift.
--
-- Gamma back-edges and headline references enter at the target's incoming link
-- midpoint (not its right/left edge), so no extra room is needed; kept at
-- (0, 0) to avoid inflating block sizes.
gammaShift :: Size
gammaShift = (0, 0)

-- | Add room for a value's incoming gamma connections.
grow :: Size -> Map.Map Id Int -> Maybe Id -> Size
grow sz _ Nothing = sz
grow (w, h) incoming (Just i) =
  let n = Map.findWithDefault 0 i incoming
      (sw, sh) = gammaShift
   in (w + n * sw, h + n * sh)

-- | Count how many gamma back-edges point at each id.
incomingGammasChain :: Chain -> Map.Map Id Int
incomingGammasChain (Chain vs) = foldl countValue Map.empty vs

incomingGammasValue :: Value -> Map.Map Id Int
incomingGammasValue = countValue Map.empty

countValue :: Map.Map Id Int -> Value -> Map.Map Id Int
countValue m (Action _ _) = m
countValue m Start = m
countValue m End = m
countValue m (Question _ _ (Chain vs) (Branch noVals mgamma)) =
  let m1 = foldl countValue m vs
      m2 = foldl countValue m1 noVals
   in case mgamma of
        Nothing -> m2
        Just g -> Map.insertWith (+) g 1 m2
countValue m (Headline _ _ (Branch vs mgamma)) =
  let m1 = foldl countValue m vs
   in case mgamma of
        Nothing -> m1
        Just g -> Map.insertWith (+) g 1 m1

-- | Map every top-level value id to its content, for resolving address labels.
contentsChain :: Chain -> Map.Map Id String
contentsChain (Chain vs) = Map.fromList (concatMap entry vs)
  where
    entry (Headline (Just i) c _) = [(i, c)]
    entry (Action (Just i) c) = [(i, c)]
    entry (Question (Just i) c _ _) = [(i, c)]
    entry _ = []

-- | Lay out a diagram into positioned steps and its total size.
layoutDiagram :: Diagram -> ([Positioned], Size)
layoutDiagram (Diagram c) = layoutChain (0, 0) (incomingGammasChain c) (contentsChain c) c

-- | Lay out a chain into positioned steps and its size (used by 'Show').
layoutChainTop :: Chain -> ([Positioned], Size)
layoutChainTop c = layoutChain (0, 0) (incomingGammasChain c) (contentsChain c) c

-- | Lay out a single value into positioned steps and its size (used by 'Show').
layoutValueTop :: Value -> ([Positioned], Size)
layoutValueTop v = layoutValue (0, 0) (incomingGammasValue v) (contentsChain (Chain [v])) v

-- | Lay out a chain vertically, returning positioned steps and its size.
layoutChain :: Origin -> Map.Map Id Int -> Map.Map Id String -> Chain -> ([Positioned], Size)
layoutChain origin incoming contents (Chain vs) = layoutValues origin incoming contents vs

-- | The id of a value, if it has one.
valueId :: Value -> Maybe Id
valueId (Action i _) = i
valueId Start = Nothing
valueId End = Nothing
valueId (Question i _ _ _) = i
valueId (Headline i _ _) = i

-- | How many incoming gamma back-edges point at a value.
incomingCount :: Map.Map Id Int -> Value -> Int
incomingCount incoming v = case valueId v of
  Just i -> Map.findWithDefault 0 i incoming
  Nothing -> 0

-- | One cell of vertical room fits this many gamma layers. Kept in sync with
-- the renderer: a cell is 'cellH' (72px) tall and each layer needs 'gammaShift'
-- (12px) of clearance.
layersPerCell :: Int
layersPerCell = 6

-- | Whole cells of vertical room to reserve above a value for its incoming
-- gamma back-edges. Layers are centered in the inter-cell gap, which fits four
-- layers; each further cell fits 'layersPerCell' more (1 cell for 5..10 gammas,
-- 2 for 11..16, and so on).
gammaPad :: Int -> Int
gammaPad n
  | n <= 4 = 0
  | otherwise = 1 + (n - 5) `div` layersPerCell

-- | Is this value a headline?
isHeadline :: Value -> Bool
isHeadline (Headline _ _ _) = True
isHeadline _ = False

-- | Lay out a run of consecutive headlines side by side. A headline that ends
-- in a reference keeps an address block on the bottom row; the others end at
-- their own body. The subsequent value flows on from the last headline's column,
-- below the whole sequence.
layoutHeadlineSequence :: Origin -> Map.Map Id Int -> Map.Map Id String -> [Value] -> ([Positioned], Size, Int)
layoutHeadlineSequence (x, y) incoming contents hs =
  let (positioned, totalW, lastCol) = go x hs
   in (positioned, (totalW, seqH), lastCol)
  where
    maxBodyH = maximum (0 : map bodyHeight hs)
    seqH = maxBodyH + if any isRef hs then 2 else 1

    bodyHeight (Headline _ _ (Branch body _)) = snd (snd (layoutValues (0, 0) incoming contents body))
    bodyHeight _ = 0

    isRef (Headline _ _ (Branch _ mgamma)) = case mgamma of
      Just _ -> True
      Nothing -> False
    isRef _ = False

    go _ [] = ([], 0, 0)
    go cx (Headline i content body : rest) =
      let (ps, sz) = layoutHeadline (cx, y) incoming contents maxBodyH i content body
       in case rest of
            [] -> (ps, fst sz, cx - x)
            _ ->
              let (ps', w, lc) = go (cx + fst sz) rest
               in (ps ++ ps', fst sz + w, lc)
    go _ _ = ([], 0, 0) -- unreachable: 'span' yields headlines only

layoutValues :: Origin -> Map.Map Id Int -> Map.Map Id String -> [Value] -> ([Positioned], Size)
layoutValues _ _ _ [] = ([], (0, 0))
layoutValues (x, y) incoming contents (v : vs)
  | isHeadline v =
      let (hs, rest) = span isHeadline (v : vs)
          (ps, sz, lastCol) = layoutHeadlineSequence (x, y) incoming contents hs
          (ps', sz') = layoutValues (x + lastCol, y + snd sz) incoming contents rest
       in (ps ++ ps', (max (fst sz) (lastCol + fst sz'), snd sz + snd sz'))
  | otherwise =
      let pad = gammaPad (incomingCount incoming v)
          (ps, sz) = layoutValue (x, y + pad) incoming contents v
          (ps', sz') = layoutValues (x, y + pad + snd sz) incoming contents vs
       in (ps ++ ps', above (addSize (0, pad) sz) sz')

layoutValue :: Origin -> Map.Map Id Int -> Map.Map Id String -> Value -> ([Positioned], Size)
layoutValue (x, y) incoming _ (Action i content) =
  let sz = grow (1, 1) incoming i
   in ([leaf (Step Leaf "Action" i content) (x, y) sz], sz)
layoutValue (x, y) _ _ Start = ([leaf (Step Leaf "Start" Nothing "") (x, y) (1, 1)], (1, 1))
layoutValue (x, y) _ _ End = ([leaf (Step Leaf "End" Nothing "") (x, y) (1, 1)], (1, 1))
layoutValue (x, y) incoming contents (Question i content yes no) =
  layoutQuestion (x, y) incoming contents i content yes no
layoutValue (x, y) incoming contents (Headline i content b@(Branch body _)) =
  let bodyH = snd (snd (layoutValues (0, 0) incoming contents body))
   in layoutHeadline (x, y) incoming contents bodyH i content b

layoutQuestion :: Origin -> Map.Map Id Int -> Map.Map Id String -> Maybe Id -> String -> Chain -> Branch -> ([Positioned], Size)
layoutQuestion (x, y) incoming contents i content yes (Branch noVals mgamma) =
  (openQ : openYes : yesPs ++ [closeYes, openNo] ++ noPs ++ [closeNo, closeQ] ++ gammaEndPs, qSize)
  where
    (yesPs, yesSize) = layoutChain (x, y + 1) incoming contents yes
    (noPs, noSize) = layoutValues (x + fst yesSize, y + 1) incoming contents noVals
    structural = addSize (0, 1) (beside yesSize noSize)
    qSize = grow structural incoming i
    openQ = Positioned (Step Open "Question" i content) (Just ((x, y), qSize))
    openYes = marker (Step Open "YES" Nothing "")
    closeYes = marker (Step Close "YES" Nothing "")
    openNo = marker (Step Open "NO" Nothing "")
    closeNo = marker (Step Close "NO" Nothing "")
    closeQ = marker (Step Close "Question" Nothing "")
    gammaEndPs = case mgamma of
      Nothing -> []
      Just g -> [marker (Step Gamma "Gamma" (Just g) "")]

-- | Lay out a headline: a title row, a body chain, and (only when it ends in a
-- reference) an address block showing the referenced headline's content, sitting
-- on the sequence's bottom row. A headline without a reference ends at its body.
layoutHeadline :: Origin -> Map.Map Id Int -> Map.Map Id String -> Int -> Maybe Id -> String -> Branch -> ([Positioned], Size)
layoutHeadline (x, y) incoming contents maxBodyH i content (Branch body mgamma) =
  (openH : bodyPs ++ addressPs ++ [closeH] ++ refPs, hSize)
  where
    (bodyPs, bodySize) = layoutValues (x, y + 1) incoming contents body
    bodyW = max 1 (fst bodySize)
    bodyH = snd bodySize
    addressPs = case mgamma of
      Just g -> [leaf (Step Leaf "Address" Nothing (Map.findWithDefault g g contents)) (x, y + 1 + maxBodyH) (1, 1)]
      Nothing -> []
    hSize = case mgamma of
      Just _ -> (bodyW, maxBodyH + 2)
      Nothing -> (bodyW, bodyH + 1)
    openH = Positioned (Step Open "Headline" i content) (Just ((x, y), hSize))
    closeH = marker (Step Close "Headline" Nothing "")
    refPs = case mgamma of
      Nothing -> []
      Just g -> [marker (Step Reference "Gamma" (Just g) "")]

-- | A positioned value step (an atomic value with its size).
leaf :: Step -> Origin -> Size -> Positioned
leaf s (x, y) sz = Positioned s (Just ((x, y), sz))

-- | A positioned traversal marker (no origin or size).
marker :: Step -> Positioned
marker s = Positioned s Nothing

-- Validation -------------------------------------------------------------------

-- | Validate a diagram. Gamma back-edges may only reference a block already
-- seen earlier in the traversal, while headline references may point at any
-- block defined anywhere in the diagram (earlier or later).
validate :: Diagram -> Either String ()
validate = validateSteps . map pStep . fst . layoutDiagram

validateSteps :: [Step] -> Either String ()
validateSteps steps = go Set.empty steps
  where
    allIds = Set.fromList [i | s <- steps, isDefinition s, Just i <- [stepId s]]

    isDefinition s = stepKind s /= Gamma && stepKind s /= Reference

    go _ [] = Right ()
    go seen (s : rest) =
      case stepKind s of
        Gamma -> case stepId s of
          Nothing -> Left "gamma marker without an id"
          Just g
            | g `Set.member` seen -> go seen rest
            | otherwise -> Left ("gamma points to an unknown or later block: " <> g)
        Reference -> case stepId s of
          Nothing -> Left "headline reference without an id"
          Just g
            | g `Set.member` allIds -> go seen rest
            | otherwise -> Left ("headline references an unknown headline: " <> g)
        _ -> go (addId seen s) rest

    addId seen s = case stepId s of
      Just i -> Set.insert i seen
      Nothing -> seen
