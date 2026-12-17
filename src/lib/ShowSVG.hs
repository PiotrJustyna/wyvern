module ShowSVG
  ( renderSvg,
  )
where

import Chain
import Data.List (groupBy, intercalate, sortOn)
import qualified Data.Map.Strict as Map

-- Geometry ---------------------------------------------------------------------
-- Sizes in SVG pixel units. One dogma unit maps to these; sizing will be
-- refined once text measurement is in scope.

cellW, cellH, boxW, boxH, margin, rail, gammaShift :: Double
cellW = 120.0 -- horizontal pitch between columns
cellH = 72.0 -- vertical pitch between rows (breathing room between values)
boxW = 96.0 -- drawn box width
boxH = 36.0 -- drawn box height
margin = 24.0 -- padding around the diagram
rail = 60.0 -- horizontal space reserved on each side for link rails
gammaShift = 12.0 -- spacing between stacked gamma layers (vertical and horizontal)

-- | Integer cell origin (top-left corner of a cell).
cellX :: Int -> Double
cellX = cellXf . fromIntegral

cellY :: Int -> Double
cellY = cellYf . fromIntegral

-- | Fractional cell coordinates (for centers and half-unit offsets).
cellXf :: Double -> Double
cellXf gx = margin + rail + gx * cellW

cellYf :: Double -> Double
cellYf gy = margin + gy * cellH

-- | Inset of a drawn box within its cell.
insetX, insetY :: Double
insetX = (cellW - boxW) / 2
insetY = (cellH - boxH) / 2

-- | A rendered node: its SVG elements plus the flow entry/exit points.
data Node = Node
  { nElems :: [String],
    nOrigin :: Origin,
    nSize :: Size,
    nEntry :: (Double, Double),
    nExit :: (Double, Double)
  }

-- | Environment threaded through rendering: id -> (origin, size) for link
-- targets, plus the x coordinates of the left and right link rails.
data Env = Env
  { envTargets :: Map.Map Id (Origin, Size),
    envRightRail :: Double,
    envLeftRail :: Double,
    envGammaCounts :: Map.Map Id Int
  }

-- | Tracks, per target id, the index of the next gamma back-edge to render.
-- Gammas are drawn in traversal order, so each target's gammas receive indices
-- 0, 1, 2, ... in that order (0 is the innermost onion layer).
type GammaCount = Map.Map Id Int

renderSvg :: Diagram -> String
renderSvg diagram =
  let (positioned, size) = layoutDiagram diagram
      counts = gammaCounts positioned
      maxLayers = maximum (0 : Map.elems counts)
      env = Env (idMap positioned) (rightRail (fst size)) leftRail counts
      (_, nodes, _) = renderChain Map.empty env positioned
      elems = concatMap nElems nodes <> sequentialLinks nodes <> headlineBuses positioned <> headlineBottomLinks positioned
      (w, h) = canvas size maxLayers
   in document w h elems

-- | Canvas dimensions in pixels for a diagram of the given size (in units),
-- plus enough width for the gamma rail lanes.
canvas :: Size -> Int -> (Double, Double)
canvas (w, h) maxLayers =
  ( 2 * margin + 2 * rail + fromIntegral w * cellW + extraRail maxLayers,
    2 * margin + fromIntegral h * cellH
  )
  where
    extraRail n = fromIntegral (max 0 (n - 1)) * gammaShift

-- | The x coordinate of the right-hand rail (gamma connections).
rightRail :: Int -> Double
rightRail w = margin + 2 * rail + fromIntegral w * cellW

-- | The x coordinate of the left-hand rail (headline references).
leftRail :: Double
leftRail = margin

-- | Map every user id to its positioned origin and size (leaf and open steps).
idMap :: [Positioned] -> Map.Map Id (Origin, Size)
idMap = Map.fromList . concatMap step
  where
    step (Positioned (Step _ _ (Just i) _) (Just (o, s))) = [(i, (o, s))]
    step _ = []

-- | How many gamma back-edges target each id. Drives layer centering, rail
-- lane count, and canvas width.
gammaCounts :: [Positioned] -> Map.Map Id Int
gammaCounts = foldl count Map.empty
  where
    count m (Positioned s _)
      | stepKind s == Gamma = maybe m (\g -> Map.insertWith (+) g 1 m) (stepId s)
      | otherwise = m

-- | Vertical links between consecutive nodes in a chain. Nodes laid out side by
-- side (a headline sequence) are not joined, since they run in parallel columns.
sequentialLinks :: [Node] -> [String]
sequentialLinks ns = zipWith link ns (drop 1 ns)
  where
    link a b
      | fst (nExit a) == fst (nEntry b) = line (nExit a) (nEntry b)
      | otherwise = ""

-- | Horizontal "bus" lines joining the tops of each headline sequence. A
-- sequence has a single entrance (its first headline); the bus connects the
-- remaining headlines to that entrance.
headlineBuses :: [Positioned] -> [String]
headlineBuses ps = concatMap elemsFor groups
  where
    opens = [o | Positioned s (Just (o, _)) <- ps, stepKind s == Open, stepName s == "Headline"]
    groups = groupBy (\(_, y1) (_, y2) -> y1 == y2) (sortOn (\(x, y) -> (y, x)) opens)
    elemsFor g@((x0, y0) : _) =
      let (xN, _) = last g
          busY = cellY y0
          stubs = [line (cellXf (fromIntegral x + 0.5), busY) (cellXf (fromIntegral x + 0.5), busY + insetY) | (x, _) <- g]
          bus = if x0 == xN then [] else [line (cellXf (fromIntegral x0 + 0.5), busY) (cellXf (fromIntegral xN + 0.5), busY)]
       in stubs <> bus
    elemsFor [] = []

-- | Render a chain of values (leaves, questions, headlines) until a close
-- marker or the end of the list.
renderChain :: GammaCount -> Env -> [Positioned] -> (GammaCount, [Node], [Positioned])
renderChain gc _ [] = (gc, [], [])
renderChain gc env (p : ps)
  | isClose p = (gc, [], p : ps)
  | isLeaf p =
      let (gc', ns, rest) = renderChain gc env ps
       in (gc', leafNode p : ns, rest)
  | isOpenQuestion p =
      let (gc1, qn, rest1) = renderQuestion gc env p ps
          (gc2, ns, rest2) = renderChain gc1 env rest1
       in (gc2, qn : ns, rest2)
  | isOpenHeadline p =
      let (gc1, hn, rest1) = renderHeadline gc env p ps
          (gc2, ns, rest2) = renderChain gc1 env rest1
       in (gc2, hn : ns, rest2)
  | otherwise = renderChain gc env ps -- skip unrecognized steps for safety

isClose :: Positioned -> Bool
isClose p = stepKind (pStep p) == Close

isLeaf :: Positioned -> Bool
isLeaf p = stepKind (pStep p) == Leaf

isOpenQuestion :: Positioned -> Bool
isOpenQuestion p = stepKind (pStep p) == Open && stepName (pStep p) == "Question"

isOpenHeadline :: Positioned -> Bool
isOpenHeadline p = stepKind (pStep p) == Open && stepName (pStep p) == "Headline"

leafOrigin :: Positioned -> Origin
leafOrigin (Positioned _ (Just (o, _))) = o
leafOrigin _ = (0, 0)

-- | The text label shown inside a leaf's box.
label :: Step -> String
label s = if null (stepContent s) then stepName s else stepContent s

leafNode :: Positioned -> Node
leafNode p =
  let (gx, gy) = leafOrigin p
      x = cellX gx + (cellW - boxW) / 2
      y = cellY gy + (cellH - boxH) / 2
      cx = x + boxW / 2
      s = pStep p
   in Node
        { nElems = [rect x y boxW boxH, text cx (y + boxH / 2) (label s)],
          nOrigin = (gx, gy),
          nSize = (1, 1),
          nEntry = (cx, y),
          nExit = (cx, y + boxH)
        }

-- | Render a question: its header box, both branches, and the links that join
-- them. Returns the question node and the remaining steps.
renderQuestion :: GammaCount -> Env -> Positioned -> [Positioned] -> (GammaCount, Node, [Positioned])
renderQuestion gc env openQ (openYes : rest) =
  let Just ((qx, qy), (qW, qH)) = pValue openQ
      (gc1, yesNodes, rest1) = renderChain gc env rest
      (closeYes : rest2) = rest1
      (openNo : rest3) = rest2
      (gc2, noNodes, rest4) = renderChain gc1 env rest3
      (closeNo : rest5) = rest4
      (closeQ : rest6) = rest5
      (mgamma, rest7) = takeGamma rest6
      yesW = branchWidth qx yesNodes
      yesCenter = fromIntegral qx + 0.5
      qContent = stepContent (pStep openQ)
      exit = (cellXf yesCenter, cellY (qy + qH))
      entry = (cellXf yesCenter, cellY qy + insetY)
      titleBottom = (cellXf yesCenter, cellY qy + insetY + boxH)
      titleRight = (cellX qx + insetX + boxW, cellY qy + insetY + boxH / 2)
      noCenterX = cellXf (fromIntegral qx + fromIntegral yesW + 0.5)
      (gc3, noEnd) = case mgamma of
        Nothing -> (gc2, mergeLast noNodes exit)
        Just g ->
          let k = Map.findWithDefault 0 g gc2
           in (Map.insert g (k + 1) gc2, gammaLink env noNodes exit g k)
      elems =
        questionTitleBox qx qy qContent
          <> concatMap nElems yesNodes
          <> concatMap nElems noNodes
          <> titleToYes titleBottom yesNodes exit
          <> titleToNo titleRight noCenterX noNodes exit
          <> sequentialLinks yesNodes
          <> sequentialLinks noNodes
          <> mergeLast yesNodes exit
          <> noEnd
   in (gc3, Node elems (qx, qy) (qW, qH) entry exit, rest7)
renderQuestion gc _ openQ _ = (gc, leafNode openQ, []) -- unreachable for well-formed layout

-- | Render a headline: a title block above its body chain, plus the optional
-- reference to another headline. Returns the headline node and remaining steps.
renderHeadline :: GammaCount -> Env -> Positioned -> [Positioned] -> (GammaCount, Node, [Positioned])
renderHeadline gc env openH steps =
  let Just ((hx, hy), (hW, hH)) = pValue openH
      (gc1, bodyNodes, rest1) = renderChain gc env steps
      (closeH : rest2) = rest1
      (mref, rest3) = takeReference rest2
      center = fromIntegral hx + 0.5
      content = stepContent (pStep openH)
      exit = (cellXf center, cellY (hy + hH))
      entry = (cellXf center, cellY hy)
      endLink = [] -- references are drawn once per sequence (see headlineBottomLinks)
      exitLinks = case mref of
        Just _ -> [] -- the address terminates the chain and links to the bottom bus
        Nothing -> branchEndLinks bodyNodes exit
      elems =
        headlineBox hx hy content
          <> concatMap nElems bodyNodes
          <> sequentialLinks bodyNodes
          <> branchStartLinks center hy bodyNodes exit
          <> exitLinks
   in (gc1, Node elems (hx, hy) (hW, hH) entry exit, rest3)

-- | Width (in units) of a branch, from its nodes' origins/sizes.
branchWidth :: Int -> [Node] -> Int
branchWidth baseX nodes =
  case nodes of
    [] -> 0
    _ -> maximum [fst (nOrigin n) + fst (nSize n) - baseX | n <- nodes]

questionTitleBox :: Int -> Int -> String -> [String]
questionTitleBox qx qy content =
  let x = cellX qx + insetX
      y = cellY qy + insetY
   in [ rect x y boxW boxH,
        text (x + boxW / 2) (y + boxH / 2) content
      ]

titleToYes :: (Double, Double) -> [Node] -> (Double, Double) -> [String]
titleToYes start yesNodes exit =
  case yesNodes of
    [] -> [mergeLink start exit]
    (n : _) -> [line start (nEntry n)]

titleToNo :: (Double, Double) -> Double -> [Node] -> (Double, Double) -> [String]
titleToNo start noCenterX noNodes exit =
  case noNodes of
    [] -> [mergeLink start exit]
    (n : _) ->
      let (_, entryY) = nEntry n
       in [polyline [start, (noCenterX, snd start), (noCenterX, entryY)]]

mergeLast :: [Node] -> (Double, Double) -> [String]
mergeLast nodes exit =
  case reverse nodes of
    (n : _) -> [mergeLink (nExit n) exit]
    [] -> []

headlineBox :: Int -> Int -> String -> [String]
headlineBox hx hy content =
  let x = cellX hx + insetX
      y = cellY hy + insetY
   in [ rect x y boxW boxH,
        text (x + boxW / 2) (y + boxH / 2) content
      ]

-- | Links from a header's bottom edge to its branch (or straight to the exit
-- point when the branch is empty).
branchStartLinks :: Double -> Int -> [Node] -> (Double, Double) -> [String]
branchStartLinks centerX qy nodes exit =
  case nodes of
    [] -> [mergeLink (cellXf centerX, cellY qy + insetY + boxH) exit]
    (n : _) -> [line (cellXf centerX, cellY qy + insetY + boxH) (nEntry n)]

-- | Links from the last value of a branch down to the header's exit point.
branchEndLinks :: [Node] -> (Double, Double) -> [String]
branchEndLinks nodes exit =
  case reverse nodes of
    (n : _) -> [mergeLink (nExit n) exit]
    [] -> []

-- | A gamma back-edge: drop from the last node of the NO branch as a regular
-- connection, turn right to the rail at the question's exit level (halfway
-- between that node and the next value), then travel the rail and enter the
-- target's incoming link at layer 'k' (0 is the innermost onion layer). The
-- arrow head lands on that layer.
gammaLink :: Env -> [Node] -> (Double, Double) -> Id -> Int -> [String]
gammaLink _ [] _ _ _ = []
gammaLink env noNodes (_, turnY) g k =
  case Map.lookup g (envTargets env) of
    Nothing -> []
    Just ((tx, ty), _) ->
      let (sx, sy) = nExit (last noNodes)
          n = Map.findWithDefault 1 g (envGammaCounts env)
          rx = envRightRail env + fromIntegral k * gammaShift
          tx' = cellXf (fromIntegral tx + 0.5)
          ty' = cellYf (fromIntegral ty) + (fromIntegral (n - 1) / 2 - fromIntegral k) * gammaShift
       in [arrowPolyline [(sx, sy), (sx, turnY), (rx, turnY), (rx, ty'), (tx', ty')]]

-- | Per headline sequence: a bottom bus joining its address blocks, plus a single
-- reference line that leaves the first address out the left and returns to the
-- sequence's entrance (the top bus). One arrow head per sequence.
headlineBottomLinks :: [Positioned] -> [String]
headlineBottomLinks ps = concatMap forSeq seqs
  where
    opens = [(o, s) | Positioned st (Just (o, s)) <- ps, stepKind st == Open, stepName st == "Headline"]
    seqs = groupBy sameY (sortOn (\((x, y), _) -> (y, x)) opens)
    sameY ((_, y1), _) ((_, y2), _) = y1 == y2
    addrs = [o | Positioned st (Just (o, _)) <- ps, stepKind st == Leaf, stepName st == "Address"]

    forSeq (((x0, y0), (_, h0)) : rest) =
      let seqH = foldl max h0 [h | (_, (_, h)) <- rest]
          bottomBusY = cellY (y0 + seqH)
          topBusY = cellY y0
          addrRow = y0 + seqH - 1
          addrXs = map fst (sortOn fst [(x, r) | (x, r) <- addrs, r == addrRow])
       in case addrXs of
            [] -> []
            (a : _) ->
              let xLast = foldl max a addrXs
                  stubs = [line (cellXf (fromIntegral x + 0.5), bottomBusY) (cellXf (fromIntegral x + 0.5), bottomBusY - insetY) | x <- addrXs]
                  bus = line (cellXf (fromIntegral a + 0.5), bottomBusY) (cellXf (fromIntegral xLast + 0.5), bottomBusY)
                  ref = arrowPolyline [(cellXf (fromIntegral x0 + 0.5), bottomBusY), (leftRail, bottomBusY), (leftRail, topBusY), (cellXf (fromIntegral x0 + 0.5), topBusY)]
               in stubs <> [bus] <> [ref]
    forSeq [] = []

-- | Consume an optional trailing gamma marker.
takeGamma :: [Positioned] -> (Maybe Id, [Positioned])
takeGamma (p : ps)
  | stepKind (pStep p) == Gamma = (stepId (pStep p), ps)
  | otherwise = (Nothing, p : ps)
takeGamma [] = (Nothing, [])

-- | Consume an optional trailing headline-reference marker.
takeReference :: [Positioned] -> (Maybe Id, [Positioned])
takeReference (p : ps)
  | stepKind (pStep p) == Reference = (stepId (pStep p), ps)
  | otherwise = (Nothing, p : ps)
takeReference [] = (Nothing, [])

-- | Route from a point down to a lower point: straight if aligned, otherwise a
-- down-then-across dogleg.
mergeLink :: (Double, Double) -> (Double, Double) -> String
mergeLink (x1, y1) (x2, y2)
  | x1 == x2 = line (x1, y1) (x2, y2)
  | otherwise = polyline [(x1, y1), (x1, y2), (x2, y2)]

-- SVG primitives ---------------------------------------------------------------

rectAt :: String -> Double -> Double -> Double -> Double -> String
rectAt cls x y w h =
  "<rect class=\"" <> cls <> "\" x=\"" <> num x <> "\" y=\"" <> num y <> "\" width=\"" <> num w <> "\" height=\"" <> num h <> "\" rx=\"4\"/>\n"

rect :: Double -> Double -> Double -> Double -> String
rect = rectAt "box"

text :: Double -> Double -> String -> String
text x y s =
  "<text class=\"label\" x=\"" <> num x <> "\" y=\"" <> num y <> "\" text-anchor=\"middle\" dominant-baseline=\"central\">" <> escape s <> "</text>\n"

line :: (Double, Double) -> (Double, Double) -> String
line (x1, y1) (x2, y2)
  | x1 == x2 && y1 == y2 = ""
  | otherwise =
      "<line class=\"link\" x1=\"" <> num x1 <> "\" y1=\"" <> num y1 <> "\" x2=\"" <> num x2 <> "\" y2=\"" <> num y2 <> "\"/>\n"

polyline :: [(Double, Double)] -> String
polyline = polylineWith ""

-- | A polyline terminated by an arrow head, used only for gamma back-edges and
-- headline references.
arrowPolyline :: [(Double, Double)] -> String
arrowPolyline = polylineWith " marker-end=\"url(#arrow)\""

polylineWith :: String -> [(Double, Double)] -> String
polylineWith extra pts =
  "<polyline class=\"link\" fill=\"none\"" <> extra <> " points=\"" <> intercalate " " (map pt pts) <> "\"/>\n"
  where
    pt (x, y) = num x <> "," <> num y

document :: Double -> Double -> [String] -> String
document w h body =
  "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\""
    <> num w
    <> "\" height=\""
    <> num h
    <> "\" viewBox=\"0 0 "
    <> num w
    <> " "
    <> num h
    <> "\">\n"
    <> style
    <> defs
    <> concat body
    <> "</svg>\n"

style :: String
style =
  "<style>\n"
    <> "  .box { fill: #f2f4f8; stroke: #2b3a4a; stroke-width: 1.5; }\n"
    <> "  .link { stroke: #2b3a4a; stroke-width: 1.5; }\n"
    <> "  .label { font-family: sans-serif; font-size: 14px; fill: #1a2733; }\n"
    <> "  .arrow { fill: #2b3a4a; }\n"
    <> "</style>\n"

defs :: String
defs =
  "<defs>\n"
    <> "  <marker id=\"arrow\" viewBox=\"0 0 10 10\" refX=\"10\" refY=\"5\" markerWidth=\"6\" markerHeight=\"6\" orient=\"auto\">\n"
    <> "    <path d=\"M 0 0 L 10 5 L 0 10 z\" class=\"arrow\"/>\n"
    <> "  </marker>\n"
    <> "</defs>\n"

-- | Format a number, dropping a trailing @.0@ for whole values.
num :: Double -> String
num x =
  case properFraction x of
    (n, 0) -> show n
    _ -> show x

-- | Escape text for inclusion in an XML/SVG document.
escape :: String -> String
escape = concatMap esc
  where
    esc '<' = "&lt;"
    esc '>' = "&gt;"
    esc '&' = "&amp;"
    esc '"' = "&quot;"
    esc '\'' = "&apos;"
    esc c = [c]
