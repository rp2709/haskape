module Layer where

import Codec.Picture (PixelRGB8)
import Dem (Pixel(..), Slope(..), norm, Vec)

-- [Types and data modelling] [-0.2]
-- Multi-field constructors without field names: `Layer` has
-- four positional fields (a `String`, a colour, a `Bool` and the bounds) and
-- `HaskapeConfiguration` four more, explained only by a comment ("sunDirection,
-- shadeStrength, layers"). A reader cannot tell which field the `Bool` is, and
-- the tests had to write their own accessors (`layerShade`,
-- `configurationLayers`, `configFallback`) to read them. Lecture 04 teaches
-- records for exactly this (`LayerBounds` right below is one). The `Bool`
-- (shaded or flat) could also be a type. In Dem.hs, `data Slope = Slope !Vec`
-- wraps one field and should be a `newtype` (lecture 04).
data Layer = Layer String PixelRGB8 Bool LayerBounds deriving(Show, Eq)

data LayerBounds = LayerBounds{
    minAlti :: Float,
    maxAlti :: Float,
    minSlope :: Float,
    maxSlope :: Float
} deriving(Show, Eq)

-- sunDirection, shadeStrength, layers
data HaskapeConfiguration = HaskapeConfiguration Vec Float PixelRGB8 [Layer] deriving (Show, Eq)

determineLayer :: Pixel -> [Layer] -> Maybe Layer
determineLayer _ [] = Nothing
determineLayer pixel (layer@(Layer _ _ _ bounds):xs)
    | pixel `within` bounds = Just layer
    | otherwise             = determineLayer pixel xs
  where
    Pixel altitude (Slope slope) `within` b =
        altitude >= minAlti b && altitude <= maxAlti b && let sv = norm slope in (sv >= minSlope b && sv <= maxSlope b)
