module ShowText
  ( renderText,
    renderChainText,
    renderValueText,
  )
where

import Chain
import Data.List (intercalate, zipWith7)
import Data.Maybe (fromMaybe)

-- | Render a diagram as a titled table: a header with the diagram's total size,
-- then step index, connection lines, traversal name, id, origin, size, and
-- content.
renderText :: Diagram -> String
renderText d = renderTable "Diagram" sz ps
  where
    (ps, sz) = layoutDiagram d

-- | Render a chain as a titled table.
renderChainText :: Chain -> String
renderChainText c = renderTable "Chain" sz ps
  where
    (ps, sz) = layoutChainTop c

-- | Render a single value as a titled table.
renderValueText :: Value -> String
renderValueText v = renderTable "Value" sz ps
  where
    (ps, sz) = layoutValueTop v

-- | Render a size as @width x height@.
showSize :: Size -> String
showSize (w, h) = show w <> "x" <> show h

-- | Render an origin as @(x,y)@.
showOrigin :: Origin -> String
showOrigin (x, y) = "(" <> show x <> "," <> show y <> ")"

-- | The traversal name: the constructor name, prefixed with a rightward arrow
-- on opening and a leftward arrow on closing for values that span multiple
-- steps.
traversalName :: Step -> String
traversalName s =
  case stepKind s of
    Leaf -> stepName s
    Open -> "⟶ " <> stepName s
    Close -> "⟵ " <> stepName s
    Gamma -> stepName s
    Reference -> stepName s

-- | The connection column for each step: a dot for atomic steps, and a
-- vertical span (with corners) for nested values.
connections :: [Step] -> [String]
connections = go 0
  where
    go _ [] = []
    go d (s : rest) = cell d (stepKind s) : go (next d (stepKind s)) rest
    next d Open = d + 1
    next d Close = d - 1
    next d Leaf = d
    next d Gamma = d
    next d Reference = d

cell :: Int -> StepKind -> String
cell d k = intercalate " " (glyphs d k)

glyphs :: Int -> StepKind -> [String]
glyphs d Leaf = replicate d "│" <> ["•"]
glyphs d Open = replicate d "│" <> ["┌"]
glyphs d Close = replicate (d - 1) "│" <> ["└"]
glyphs d Gamma = replicate d "│" <> ["↩"]
glyphs d Reference = replicate d "│" <> ["↩"]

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
    ids = map (fromMaybe "" . stepId) st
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
