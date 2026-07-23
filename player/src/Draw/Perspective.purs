module Draw.Perspective
  ( Persp
  , XYZ
  , mkPersp
  , perspBox
  , perspBoxGeom
  , heightWidthRatio
  , perspLine
  , perspCube
  , strikePadPath
  , strikeBarPath
  , clipHighway
  , clipBelow
  , perspBand
  , perspBandsFromMap
  , perspColBand
  , perspColBandsFromMap
  ) where

import           Prelude

import           Data.Foldable      (for_)
import           Data.Int           (toNumber)
import           Data.List          as L
import           Data.Maybe         (Maybe (..))
import           Data.Time.Duration (Seconds (..), negateDuration)
import           Data.Tuple         (Tuple (..))
import           Effect             (Effect)
import           Graphics.Canvas    as C
import           Math               (log, pow)
import           OnyxMap            as Map

-- | A point in highway space:
-- |  x: 0 is the left rail, 1 is the right rail (measured at the strike line)
-- |  y: height above the highway floor (same scale as x at the strike line)
-- |  z: absolute song time of the point
type XYZ = { x :: Number, y :: Number, z :: Seconds }

-- | A perspective projection for one highway column. The vanishing point is at
-- | (horizonX, horizonY) — typically above the visible area — and the highway
-- | widens as it approaches the camera (the bottom of the rect).
type Persp =
  { rect        :: C.Rectangle
  , horizonX    :: Number
  , horizonY    :: Number
  , strikeY     :: Number      -- screen Y of the hit line
  , strikeWidth :: Number      -- highway width (px) at the strike line
  , secsToY     :: Seconds -> Number
  , yToSecs     :: Number -> Seconds
  , xyzToRender :: XYZ -> { x :: Number, y :: Number }
  , railingsX   :: Number -> { left :: Number, right :: Number }
  , minSecs     :: Seconds     -- earliest visible time (just past the strike line)
  , maxSecs     :: Seconds     -- latest visible time (near the horizon)
  , time        :: Seconds     -- current song time (z at the strike line)
  }

-- | Seconds of lookahead between the strike line and the very bottom of the view.
viewToHit :: Seconds
viewToHit = Seconds 0.75

mkPersp :: C.Rectangle -> Number -> Number -> Seconds -> Persp
mkPersp rect horizonY strikeFrac time = persp
  where
  horizonX = rect.x + rect.width * 0.5
  strikeY = rect.y + rect.height * strikeFrac
  bottomY = rect.y + rect.height
  divideSecs (Seconds a) (Seconds b) = a / b
  -- Perspective foreshortening. Notes approach the strike line at a constant
  -- rate in *time*, but on screen they must bunch up toward the horizon like
  -- real perspective. Model: one `viewToHit` of lookahead fills one "screenful"
  -- (the strike line up to the top of the rect); each further screenful of time
  -- covers a shrinking slice of the remaining strike→horizon gap, geometrically.
  --   screenfulPercent: fraction of the strike→horizon distance that the first
  --     screenful (strike→rect top) occupies.
  --   screenfulFlip (>1): the geometric ratio; screenfulFlip^(-screenfuls) is the
  --     remaining-distance multiplier, decaying to 0 at the horizon.
  screenfulPercent = (strikeY - rect.y) / (strikeY - horizonY)
  screenfulFlip = 1.0 / (1.0 - screenfulPercent)
  -- fracOf secs: 0 at the strike line, approaching (never reaching) 1 at the horizon
  fracOf secs = let
    timeBeforeHit = secs <> negateDuration time
    screenfuls = divideSecs timeBeforeHit viewToHit
    in 1.0 - pow screenfulFlip (negate screenfuls)
  secsToY secs = strikeY - fracOf secs * (strikeY - horizonY)
  -- algebraic inverse of secsToY
  yToSecs y = let
    Seconds v = viewToHit
    in Seconds (negate (log ((y - strikeY) / (strikeY - horizonY) + 1.0) / log screenfulFlip) * v) <> time
  -- highway width (px) at the strike line: the trapezoid's full width scaled by
  -- how far the strike line sits between the horizon and the bottom of the rect.
  strikeWidth = rect.width * ((strikeY - horizonY) / (bottomY - horizonY))
  -- Project a highway-space point (x across, y up, z=time) to a screen pixel.
  -- `f` is how far toward the horizon the point's time sits (0 strike .. 1 horizon),
  -- so (1 - f) is its on-screen scale: x spreads out from the centre line and the
  -- vertical extent o.y shrinks, both proportionally to remaining distance.
  xyzToRender o = let
    f = fracOf o.z
    floorY = strikeY - f * (strikeY - horizonY)
    renderX = horizonX + (o.x - 0.5) * strikeWidth * (1.0 - f)
    renderY = floorY - o.y * strikeWidth * (1.0 - f)
    in { x: renderX, y: renderY }
  railingsX y = let
    inward = rect.width * (0.5 * ((y - horizonY) / (bottomY - horizonY)))
    in { left: horizonX - inward, right: horizonX + inward }
  persp =
    { rect: rect
    , horizonX: horizonX
    , horizonY: horizonY
    , strikeY: strikeY
    , strikeWidth: strikeWidth
    , secsToY: secsToY
    , yToSecs: yToSecs
    , xyzToRender: xyzToRender
    , railingsX: railingsX
    , minSecs: yToSecs (bottomY + 50.0)
    , maxSecs: yToSecs (rect.y - 50.0)
    , time: time
    }

-- | Highway height as a multiple of its base (bottom) width.
heightWidthRatio :: Number
heightWidthRatio = 1.33

-- | top-edge width as a fraction of the base width (controls how sharply the
-- | trapezoid tapers toward the far end).
topTaper :: Number
topTaper = 0.45

-- | Bounded highway box for a column. The box is `columnWidth` wide at most and
-- | `columnWidth * heightWidthRatio` tall, bottom-anchored at `maxY`. If that
-- | height would rise above `topBound` (e.g. into the vocal area), the height is
-- | clamped to the available space and the width is reduced to keep the aspect
-- | ratio; the narrower box is centered in the column. Callers clip to `rect`.
perspBoxGeom :: Int -> Int -> Int -> Int -> { rect :: C.Rectangle, horizonY :: Number }
perspBoxGeom targetX columnWidth topBound maxY =
  { rect: { x: boxX, y: boxTop, width: boxWidth, height: boxHeight }
  , horizonY: boxTop - (topTaper / (1.0 - topTaper)) * boxHeight
  }
  where
  colW = toNumber columnWidth
  availH = toNumber maxY - toNumber topBound
  boxHeight = min (colW * heightWidthRatio) availH
  boxWidth = boxHeight / heightWidthRatio
  boxX = toNumber targetX + (colW - boxWidth) / 2.0
  boxTop = toNumber maxY - boxHeight

-- | Convenience: build the projection for a bounded highway box.
perspBox :: Int -> Int -> Int -> Int -> Number -> Seconds -> Persp
perspBox targetX columnWidth topBound maxY strikeFrac time = let
  g = perspBoxGeom targetX columnWidth topBound maxY
  in mkPersp g.rect g.horizonY strikeFrac time

-- | Build the path of a flat pad on the floor spanning lane [xl,xr] at the
-- | strike line, with a depth sized so the pad reads as square on screen.
-- | The caller sets the fill/stroke style and calls fill/stroke afterward.
strikePadPath :: C.Context2D -> Persp -> Number -> Number -> Effect Unit
strikePadPath ctx p xl xr = do
  -- Pad depth (the near→far z-extent, which reads as on-screen height) is pinned
  -- to the height a 5-fret lane produces, so strike pads are the SAME height on
  -- every instrument regardless of lane count. (Width still follows [xl,xr], so
  -- it keeps matching the width of the notes that land on it.) A 5-fret lane is
  -- 1/5 of the highway minus the 0.04 divider inset each side (= 0.12 wide);
  -- half that, scaled by the strike-line width in px, is the depth. `strikeWidth`
  -- is identical across columns (all share track3DWidth), so this is uniform.
  let half = ((1.0 / 5.0) - 0.08) / 2.0 * p.strikeWidth
      nz = p.yToSecs (p.strikeY + half)
      fz = p.yToSecs (p.strikeY - half)
      nL = p.xyzToRender { x: xl, y: 0.0, z: nz }
      nR = p.xyzToRender { x: xr, y: 0.0, z: nz }
      fL = p.xyzToRender { x: xl, y: 0.0, z: fz }
      fR = p.xyzToRender { x: xr, y: 0.0, z: fz }
  C.beginPath ctx
  C.moveTo ctx nL.x nL.y
  C.lineTo ctx nR.x nR.y
  C.lineTo ctx fR.x fR.y
  C.lineTo ctx fL.x fL.y
  C.closePath ctx

-- | Build the path of a thin full-lane bar centered on the strike line (for
-- | wide notes like kick/open, whose square pad would be enormous). Caller
-- | sets fill/stroke and fills afterward.
strikeBarPath :: C.Context2D -> Persp -> Number -> Number -> Effect Unit
strikeBarPath ctx p xl xr = do
  let za = p.time <> Seconds (-0.022)
      zb = p.time <> Seconds 0.022
      nL = p.xyzToRender { x: xl, y: 0.0, z: za }
      nR = p.xyzToRender { x: xr, y: 0.0, z: za }
      fL = p.xyzToRender { x: xl, y: 0.0, z: zb }
      fR = p.xyzToRender { x: xr, y: 0.0, z: zb }
  C.beginPath ctx
  C.moveTo ctx nL.x nL.y
  C.lineTo ctx nR.x nR.y
  C.lineTo ctx fR.x fR.y
  C.lineTo ctx fL.x fL.y
  C.closePath ctx

-- | Clip subsequent drawing to the highway trapezoid, so nothing shows in the
-- | margins beside/above the highway (e.g. out-of-window Pro Keys lanes).
clipHighway :: C.Context2D -> Persp -> Effect Unit
clipHighway ctx p = do
  let bottomY = p.rect.y + p.rect.height
      topR = p.railingsX p.rect.y
      botR = p.railingsX bottomY
  C.beginPath ctx
  C.moveTo ctx botR.left bottomY
  C.lineTo ctx topR.left p.rect.y
  C.lineTo ctx topR.right p.rect.y
  C.lineTo ctx botR.right bottomY
  C.closePath ctx
  C.clip ctx

-- | Clip to everything at or below the highway's top edge (hides the
-- | perspective overshoot above it) while leaving the side margins free —
-- | e.g. for Pro Guitar, which needs the left margin for chord names.
clipBelow :: C.Context2D -> Persp -> Effect Unit
clipBelow ctx p = do
  C.beginPath ctx
  C.rect ctx { x: -10000.0, y: p.rect.y, width: 20000.0, height: 20000.0 }
  C.clip ctx

-- | Fill a full-width translucent band over the highway floor between two
-- | times (za is the nearer/earlier time, zb the farther/later).
perspBand :: C.Context2D -> Persp -> Seconds -> Seconds -> String -> Effect Unit
perspBand ctx p za zb color = do
  let a  = p.xyzToRender { x: 0.0, y: 0.0, z: zb }
      bb = p.xyzToRender { x: 1.0, y: 0.0, z: zb }
      cc = p.xyzToRender { x: 1.0, y: 0.0, z: za }
      dd = p.xyzToRender { x: 0.0, y: 0.0, z: za }
  C.setFillStyle ctx color
  C.beginPath ctx
  C.moveTo ctx a.x a.y
  C.lineTo ctx bb.x bb.y
  C.lineTo ctx cc.x cc.y
  C.lineTo ctx dd.x dd.y
  C.closePath ctx
  C.fill ctx

-- | Draw translucent bands over every "true" region of a Map Seconds Boolean
-- | (e.g. solo sections) within the visible range.
perspBandsFromMap :: C.Context2D -> Persp -> Map.Map Seconds Boolean -> String -> Effect Unit
perspBandsFromMap ctx p m color = go edges
  where
  startsTrue = case Map.lookupLE p.minSecs m of
    Just { value: v } -> v
    Nothing           -> false
  edges = L.fromFoldable $
    [ Tuple p.minSecs startsTrue ]
    <> Map.doTupleArray (Map.zoomAscDo p.minSecs p.maxSecs m)
    <> [ Tuple p.maxSecs false ]
  go (L.Cons (Tuple s1 b1) rest@(L.Cons (Tuple s2 _) _)) = do
    when b1 $ perspBand ctx p s1 s2 color
    go rest
  go _ = pure unit

-- | Column-scoped version of perspBand: fill a band over the highway floor
-- | within lane [xl,xr] between two times (za nearer/earlier, zb farther). Used
-- | for freeform (trill/tremolo/roll) lanes, which mark individual columns.
perspColBand :: C.Context2D -> Persp -> Number -> Number -> Seconds -> Seconds -> String -> Effect Unit
perspColBand ctx p xl xr za zb color = do
  let a  = p.xyzToRender { x: xl, y: 0.0, z: zb }
      bb = p.xyzToRender { x: xr, y: 0.0, z: zb }
      cc = p.xyzToRender { x: xr, y: 0.0, z: za }
      dd = p.xyzToRender { x: xl, y: 0.0, z: za }
  C.setFillStyle ctx color
  C.beginPath ctx
  C.moveTo ctx a.x a.y
  C.lineTo ctx bb.x bb.y
  C.lineTo ctx cc.x cc.y
  C.lineTo ctx dd.x dd.y
  C.closePath ctx
  C.fill ctx

-- | Column-scoped version of perspBandsFromMap: draw bands over the "true"
-- | regions of a Map Seconds Boolean within lane [xl,xr] (raw freeform-lane
-- | data, as used by Pro Guitar and Drums).
perspColBandsFromMap :: C.Context2D -> Persp -> Number -> Number -> Map.Map Seconds Boolean -> String -> Effect Unit
perspColBandsFromMap ctx p xl xr m color = go edges
  where
  startsTrue = case Map.lookupLE p.minSecs m of
    Just { value: v } -> v
    Nothing           -> false
  edges = L.fromFoldable $
    [ Tuple p.minSecs startsTrue ]
    <> Map.doTupleArray (Map.zoomAscDo p.minSecs p.maxSecs m)
    <> [ Tuple p.maxSecs false ]
  go (L.Cons (Tuple s1 b1) rest@(L.Cons (Tuple s2 _) _)) = do
    when b1 $ perspColBand ctx p xl xr s1 s2 color
    go rest
  go _ = pure unit

-- | Stroke a line between two highway-space points.
perspLine :: C.Context2D -> Persp -> XYZ -> XYZ -> Effect Unit
perspLine ctx p a b = do
  let a' = p.xyzToRender a
      b' = p.xyzToRender b
  C.beginPath ctx
  C.moveTo ctx a'.x a'.y
  C.lineTo ctx b'.x b'.y
  C.stroke ctx

-- | Fill + outline a box in highway space (front face plus the two visible side
-- | faces), using the context's current fill style.
perspCube
  :: C.Context2D
  -> Persp
  -> { x1 :: Number, x2 :: Number, y1 :: Number, y2 :: Number, z1 :: Seconds, z2 :: Seconds }
  -> Effect Unit
perspCube ctx p o = do
  let frontTL = p.xyzToRender { x: o.x1, y: o.y1, z: o.z1 }
      frontTR = p.xyzToRender { x: o.x2, y: o.y1, z: o.z1 }
      frontBL = p.xyzToRender { x: o.x1, y: o.y2, z: o.z1 }
      frontBR = p.xyzToRender { x: o.x2, y: o.y2, z: o.z1 }
      backTL = p.xyzToRender { x: o.x1, y: o.y1, z: o.z2 }
      backTR = p.xyzToRender { x: o.x2, y: o.y1, z: o.z2 }
      backBL = p.xyzToRender { x: o.x1, y: o.y2, z: o.z2 }
      backBR = p.xyzToRender { x: o.x2, y: o.y2, z: o.z2 }
      backLeftHidden = frontBL.x <= backBL.x
      backRightHidden = backBR.x <= frontBR.x
      drawFace xy xys = do
        C.beginPath ctx
        C.moveTo ctx xy.x xy.y
        for_ xys \q -> C.lineTo ctx q.x q.y
        C.closePath ctx
        C.fill ctx
        C.stroke ctx
  -- (caller sets strokeStyle + lineWidth)
  -- top face then sides then front, so the front sits on top
  drawFace frontTL [frontTR, backTR, backTL]
  unless backLeftHidden $ drawFace frontTL [frontBL, backBL, backTL]
  unless backRightHidden $ drawFace frontTR [frontBR, backBR, backTR]
  drawFace frontTL [frontTR, frontBR, frontBL]
