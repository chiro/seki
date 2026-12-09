{- | Integer geometry in river's global logical coordinate space.

Coordinates are signed, rectangles are half-open, and construction reports
'GeometryError' instead of wrapping on 'Data.Int.Int32' overflow.
-}
module Seki.Core.Geometry (
  Point (..),
  OutputRect (..),
  Size,
  sizeWidth,
  sizeHeight,
  mkSize,
  Rect,
  rectOrigin,
  rectSize,
  rectX,
  rectY,
  rectWidth,
  rectHeight,
  mkRect,
  GeometryError (..),
  translate,
  mirror,
  splitVertically,
  splitHorizontally,
  splitVerticallyBy,
  splitHorizontallyBy,
) where

import Data.Int (Int32)
import Seki.Internal.Core.Geometry (
  GeometryError (..),
  OutputRect (..),
  Point (..),
  Rect,
  Size,
  mirror,
  mkRect,
  mkSize,
  rectHeight,
  rectWidth,
  rectX,
  rectY,
  splitHorizontally,
  splitHorizontallyBy,
  splitVertically,
  splitVerticallyBy,
  translate,
 )
import Seki.Internal.Core.Geometry qualified as Internal

-- | The width in logical pixels.
sizeWidth :: Size -> Int32
sizeWidth = Internal.sizeWidth

-- | The height in logical pixels.
sizeHeight :: Size -> Int32
sizeHeight = Internal.sizeHeight

-- | The top-left corner.
rectOrigin :: Rect -> Point
rectOrigin = Internal.rectOrigin

-- | The width and height.
rectSize :: Rect -> Size
rectSize = Internal.rectSize
