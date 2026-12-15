module Chain
  ( Chain (..),
    Diagram (..),
    Value (..),
    NonEmpty (..),
    Id,
  )
where

import Data.List (intercalate)
import Data.List.NonEmpty (NonEmpty (..))

-- | A programmatically assigned identifier.
type Id = Int

-- | A non-empty chain of values.
newtype Chain = Chain (NonEmpty Value)
  deriving (Eq)

-- | A value in a diagram: a terminator ('Start'/'End'), an 'Action', or a
-- 'Question' with YES/NO branches.
data Value
  = Action Id String
  | Start
  | End
  | Question Id String Chain Chain
  deriving (Eq)

-- | A diagram: the outermost chain.
newtype Diagram = Diagram Chain
  deriving (Eq)

-- | Show a diagram as a linear, stack-like traversal: one value per line,
-- indented by depth, with explicit begin/end markers for questions and their
-- YES/NO branches.
instance Show Diagram where
  show (Diagram c) = show c

instance Show Chain where
  show (Chain ne) = render 0 ne

instance Show Value where
  show = renderValue 0

render :: Int -> NonEmpty Value -> String
render n (v :| vs) = intercalate "\n" (map (renderValue n) (v : vs))

renderValue :: Int -> Value -> String
renderValue n (Action i content) = pad n ("Action " <> show i <> ": " <> content)
renderValue n Start = pad n "Start"
renderValue n End = pad n "End"
renderValue n (Question i content yes no) =
  intercalate
    "\n"
    [ pad n ("Question " <> show i <> ": " <> content <> " begins"),
      renderBranch (n + 1) "YES" yes,
      renderBranch (n + 1) "NO" no,
      pad n ("Question " <> show i <> " ends")
    ]

renderBranch :: Int -> String -> Chain -> String
renderBranch n label (Chain ne) =
  intercalate
    "\n"
    [ pad n (label <> " begins"),
      render (n + 1) ne,
      pad n (label <> " ends")
    ]

pad :: Int -> String -> String
pad n s = replicate (n * 2) ' ' <> s
