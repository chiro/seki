{- | The layout with a master column on the left and the other windows stacked
on the right.

Ported from @XMonad.Layout@ in xmonad 0.18.1 (BSD-3-Clause, see
@THIRD_PARTY_NOTICES.md@), with xmonad's semantics. Tiles of zero width or
height stay in the result; the scene planner treats them as omitted.
-}
module Seki.Internal.Layout.Tall (
  Tall (..),
  tile,
) where

import Control.Applicative ((<|>))
import Data.Ratio ((%))
import GHC.Read (expectP, parens, readField)
import Seki.Internal.Core.Geometry (Rect, splitHorizontallyBy, splitVertically)
import Seki.Internal.Core.Layout (IncMasterN (..), LayoutClass (..), Resize (..), fromMessage)
import Seki.Internal.Core.StackSet (integrate)
import Text.ParserCombinators.ReadPrec (ReadPrec, pfail, prec, reset, step)
import Text.Read (Lexeme (Ident, Punc, Symbol), Read (..), readListDefault, readListPrecDefault)

{- | A master column on the left and the other windows stacked on the right.
'Shrink' and 'Expand' change the ratio, and t'IncMasterN' changes the number of
masters. @def@ uses @Tall 1 (3 / 100) (1 / 2)@.
-}
data Tall = Tall
  { tallNMaster :: !Int
  -- ^ The number of master windows. A negative number counts as none.
  , tallRatioIncrement :: !Rational
  -- ^ How much 'Shrink' and 'Expand' change the ratio.
  , tallRatio :: !Rational
  -- ^ The master column's share of the width.
  }
  deriving (Eq, Show)

instance Read Tall where
  readPrec =
    parens $
      prec 11 $ do
        expectP (Ident "Tall")
        expectP (Punc "{")
        nmaster <- readField "tallNMaster" (reset readPrec)
        expectP (Punc ",")
        delta <- readField "tallRatioIncrement" (reset readRationalPrec)
        expectP (Punc ",")
        frac <- readField "tallRatio" (reset readRationalPrec)
        expectP (Punc "}")
        pure (Tall nmaster delta frac)
   where
    readRationalPrec :: ReadPrec Rational
    readRationalPrec =
      parens $
        prec 7 $ do
          num <- step readPrec
          expectP (Symbol "%")
          den <- step readPrec
          if den <= (0 :: Integer)
            then pfail
            else pure (num % den)

  readList = readListDefault
  readListPrec = readListPrecDefault

{- | A ratio of exactly 0 omits the masters and a ratio of exactly 1 omits the
other windows, so neither gets a zero-width column.
-}
instance LayoutClass Tall where
  pureLayout (Tall nmaster _ frac) r s
    | frac == 0 = drop nmaster placed
    | frac == 1 = take nmaster placed
    | otherwise = placed
   where
    ws = integrate s
    placed = zip ws (tile frac r nmaster (length ws))

  pureMessage (Tall nmaster delta frac) m =
    (resize <$> fromMessage m) <|> (incMaster <$> fromMessage m)
   where
    resize Shrink = Tall nmaster delta (ratio (frac - delta))
    resize Expand = Tall nmaster delta (ratio (frac + delta))
    ratio = max 0 . min 1
    incMaster (IncMasterN d) = Tall (if d > maxBound - masters then maxBound else max 0 (masters + d)) delta frac
    masters = max 0 nmaster

  description _ = "Tall"

{- | Tile @n@ windows with @nmaster@ of them in a left column taking @frac@ of
the width. Without masters, or with no more windows than masters, one column
holds every window.
-}
tile :: Rational -> Rect -> Int -> Int -> [Rect]
tile frac r nmaster n
  | n <= nmaster || nmaster <= 0 = splitVertically n r
  | otherwise = splitVertically nmaster r1 ++ splitVertically (n - nmaster) r2
 where
  (r1, r2) = splitHorizontallyBy frac r
