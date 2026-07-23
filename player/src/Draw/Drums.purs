module Draw.Drums (drawDrums, drawDrumsPerspective, drawDrumsP) where

import           Prelude
import           Math               (pow, log)

import           Data.Array         (cons, range, snoc)
import           Data.Foldable      (for_, any)
import           Data.Int           (round, toNumber)
import           Data.List          as L
import           Data.Maybe         (Maybe (..), fromMaybe)
import           Data.Time.Duration (Seconds (..), negateDuration)
import           Data.Tuple         (Tuple (..))
import           Graphics.Canvas    as C

import           Draw.Common        (Draw, drawImage, drawLane, fillRect,
                                     secToNum, setFillStyle, drawBeats, BadgeInfo, drawBadgeVertical)
import           Draw.Perspective   (perspBox, perspCube, perspLine, strikePadPath, perspBand, clipHighway, perspBandsFromMap, perspColBandsFromMap)
import           Images
import           OnyxMap            as Map
import           Song               (DrumMode (..), Drums (..), Gem (..))
import           Style              (customize)

-- | Drawer-shaped wrapper: lays out the perspective drum highway in this
-- | track's column (so it composes with the other 3D tracks left-to-right).
drawDrumsP :: Drums -> BadgeInfo -> Int -> Draw Int
drawDrumsP (Drums drums) badge targetX stuff = do
  let ctx = stuff.context
      perspWidth = stuff.track3DWidth
      p = perspBox targetX perspWidth stuff.track3DTop stuff.maxY 0.78 stuff.time
      rect = p.rect
      bottomY = rect.y + rect.height
      numLanes = case drums.mode of
        Drums5 -> 5
        _      -> 4
      nLanes = toNumber numLanes
      handed i = if stuff.app.settings.leftyFlip then numLanes - 1 - i else i
      -- normalized edges (0 left rail .. 1 right rail) of lane i, with a 0.03 inset each side
      laneBounds i = let h = handed i in { l: toNumber h / nLanes + 0.03, r: toNumber (h + 1) / nLanes - 0.03 }
      kickColor = case drums.mode of
        Drums5 -> "#b14fd6" -- purple in 5-lane mode
        _      -> "#e8ad19" -- orange otherwise
      energyFill = "#6cf7c6"
      -- Every drum gem (toms, cymbals, hi-hat variants, rimshot) collapses onto
      -- one of the colour lanes: 0 red/snare, 1 yellow, 2 blue, 3 (5-lane) orange,
      -- last lane green. Kick is -1 — it has no lane and draws full-width.
      gemLane g = case g of
        Red      -> 0
        Rimshot  -> 0
        YTom     -> 1
        YCym     -> 1
        HHOpen   -> 1
        HHSizzle -> 1
        HHPedal  -> 1
        BTom     -> 2
        BCym     -> 2
        OCym     -> 3
        GTom     -> numLanes - 1
        GCym     -> numLanes - 1
        Kick     -> -1
      gemColor g = case g of
        Red      -> "#e55050"
        Rimshot  -> "#e55050"
        YTom     -> "#e1ea2c"
        YCym     -> "#e1ea2c"
        HHOpen   -> "#e1ea2c"
        HHSizzle -> "#e1ea2c"
        HHPedal  -> "#e1ea2c"
        BTom     -> "#2c8eea"
        BCym     -> "#2c8eea"
        OCym     -> "#e8ad19"
        GTom     -> "#51e84e"
        GCym     -> "#51e84e"
        Kick     -> kickColor
      isCymbal g = case g of
        YCym     -> true
        BCym     -> true
        GCym     -> true
        OCym     -> true
        HHOpen   -> true
        HHSizzle -> true
        HHPedal  -> true
        _        -> false
      targetLanes = if numLanes == 5
        then [ Tuple 0 "#e55050", Tuple 1 "#e1ea2c", Tuple 2 "#2c8eea", Tuple 3 "#e8ad19", Tuple 4 "#51e84e" ]
        else [ Tuple 0 "#e55050", Tuple 1 "#e1ea2c", Tuple 2 "#2c8eea", Tuple 3 "#51e84e" ]
      isEnergyAt secs = case Map.lookupLE secs drums.energy of
        Just { value: b } -> b
        Nothing           -> false
  C.save ctx
  clipHighway ctx p
  -- highway floor (trapezoid)
  let topR = p.railingsX rect.y
      botR = p.railingsX bottomY
  C.setFillStyle ctx "rgb(38,38,50)"
  C.beginPath ctx
  C.moveTo ctx botR.left bottomY
  C.lineTo ctx topR.left rect.y
  C.lineTo ctx topR.right rect.y
  C.lineTo ctx botR.right bottomY
  C.closePath ctx
  C.fill ctx
  -- lane dividers
  C.setStrokeStyle ctx "rgb(72,72,92)"
  C.setLineWidth ctx 1.0
  for_ (range 1 (numLanes - 1)) \i -> perspLine ctx p
    { x: toNumber i / nLanes, y: 0.0, z: p.minSecs }
    { x: toNumber i / nLanes, y: 0.0, z: p.maxSecs }
  -- rails
  C.setStrokeStyle ctx "rgb(150,151,170)"
  C.setLineWidth ctx 2.0
  for_ [0.0, 1.0] \x -> perspLine ctx p
    { x: x, y: 0.0, z: p.minSecs }
    { x: x, y: 0.0, z: p.maxSecs }
  -- solo highlight
  perspBandsFromMap ctx p drums.solo "rgba(91,137,185,0.3)"
  -- freeform lanes (trill/tremolo/roll, and BRE): grey band on the floor under
  -- the notes, matching 2D's drawLane (each gem's lane unioned with the BRE)
  let laneGems = [Red, Rimshot, YTom, YCym, HHOpen, HHSizzle, HHPedal, BTom, BCym, OCym, GTom, GCym]
  for_ laneGems \g -> when (gemLane g >= 0) do
    let b = laneBounds (gemLane g)
        thisLane = Map.union drums.bre $ fromMaybe Map.empty $ Map.lookup g drums.lanes
    perspColBandsFromMap ctx p b.l b.r thisLane customize.freeformLane
  -- strike line
  let strikeL = p.xyzToRender { x: 0.0, y: 0.0, z: stuff.time }
      strikeR = p.xyzToRender { x: 1.0, y: 0.0, z: stuff.time }
  C.setStrokeStyle ctx "rgb(220,220,235)"
  C.setLineWidth ctx 2.0
  C.beginPath ctx
  C.moveTo ctx strikeL.x strikeL.y
  C.lineTo ctx strikeR.x strikeR.y
  C.stroke ctx
  -- strike-zone depth band (the region the pads occupy). zNear is its near
  -- (bottom) edge, zFar its far (top) edge; depth matches strikePadPath's fixed
  -- 5-lane-equivalent height, so it frames the pads exactly.
  let zoneHalf = ((1.0 / 5.0) - 0.08) / 2.0 * p.strikeWidth
      zNear = p.yToSecs (p.strikeY + zoneHalf) -- closer to viewer (bottom)
      zFar  = p.yToSecs (p.strikeY - zoneHalf) -- toward horizon (top)
      ztl = p.xyzToRender { x: 0.0, y: 0.0, z: zFar }
      ztr = p.xyzToRender { x: 1.0, y: 0.0, z: zFar }
      zbl = p.xyzToRender { x: 0.0, y: 0.0, z: zNear }
      zbr = p.xyzToRender { x: 1.0, y: 0.0, z: zNear }
      -- is the kick being auto-hit right now? (a kick note within the last 0.1s)
      kickHitting = stuff.app.settings.autoplay &&
        any (\(Tuple _ gems) -> any (\g -> gemLane g < 0) gems)
            (Map.doTupleArray (Map.zoomAscDo (stuff.time <> Seconds (-0.1)) stuff.time drums.notes))
  -- kick auto-hit: light the whole strike zone orange, drawn UNDER the pads so
  -- the area the strike line occupies flashes but the coloured pads stay on top
  when kickHitting $ perspBand ctx p zNear zFar "rgba(232,173,25,0.7)"
  -- fret targets: flat pads on the floor at the strike, sized to look square
  C.setStrokeStyle ctx "black"
  C.setLineWidth ctx 1.0
  for_ targetLanes \(Tuple i color) -> do
    let b = laneBounds i
    C.setFillStyle ctx color
    strikePadPath ctx p b.l b.r
    C.fill ctx
    C.stroke ctx
  -- orange highlight lines bracketing the strike zone (far/top + near/bottom edge)
  C.setStrokeStyle ctx "#e8ad19"
  C.setLineWidth ctx 2.0
  C.beginPath ctx
  C.moveTo ctx ztl.x ztl.y
  C.lineTo ctx ztr.x ztr.y
  C.stroke ctx
  C.beginPath ctx
  C.moveTo ctx zbl.x zbl.y
  C.lineTo ctx zbr.x zbr.y
  C.stroke ctx
  -- notes
  Map.zoomDescDo p.minSecs p.maxSecs drums.notes \secs gems -> do
    let futureSecs = secToNum $ secs <> negateDuration stuff.time
        energy = isEnergyAt secs
    if stuff.app.settings.autoplay && futureSecs <= 0.0
      then when ((-0.1) < futureSecs) $ for_ gems \g -> when (gemLane g >= 0) do
        -- light the struck lane's pad white (the kick flash is the orange
        -- strike-zone band drawn under the pads above)
        C.setFillStyle ctx "rgba(255,255,255,0.55)"
        let b = laneBounds (gemLane g)
        strikePadPath ctx p b.l b.r
        C.fill ctx
      else for_ gems \g -> do
        C.setStrokeStyle ctx "black"
        C.setLineWidth ctx 1.5
        C.setFillStyle ctx (if energy then energyFill else gemColor g)
        -- kick has no lane: a low (0.045) full-width bar; everything else is a
        -- lane-wide cube, ±0.012 s thick in z (so it has front/back faces)
        if gemLane g < 0
          then perspCube ctx p { x1: 0.04, x2: 0.96, y1: 0.045, y2: 0.0, z1: secs <> Seconds (-0.012), z2: secs <> Seconds 0.012 }
          else let b = laneBounds (gemLane g)
                   noteH = 0.09             -- height of a normal note
                   cymbalCubeH = 0.072      -- cymbal base cube (shorter than a note)
                   cubeH = if isCymbal g then cymbalCubeH else noteH
               in do
                  perspCube ctx p { x1: b.l, x2: b.r, y1: cubeH, y2: 0.0, z1: secs <> Seconds (-0.012), z2: secs <> Seconds 0.012 }
                  -- Cymbal marker: a white triangle on the cube's top face (toms
                  -- get a plain cube). Apex sits 0.038 above the cube top, base
                  -- half-width 0.27 of the lane — i.e. a spike pointing up.
                  when (isCymbal g) do
                    let midX = (b.l + b.r) / 2.0
                        halfBase = (b.r - b.l) * 0.27
                        apex  = p.xyzToRender { x: midX, y: cymbalCubeH + 0.038, z: secs }
                        baseL = p.xyzToRender { x: midX - halfBase, y: cymbalCubeH, z: secs }
                        baseR = p.xyzToRender { x: midX + halfBase, y: cymbalCubeH, z: secs }
                    C.setFillStyle ctx "rgba(255,255,255,0.9)"
                    C.setStrokeStyle ctx "black"
                    C.setLineWidth ctx 1.0
                    C.beginPath ctx
                    C.moveTo ctx apex.x apex.y
                    C.lineTo ctx baseL.x baseL.y
                    C.lineTo ctx baseR.x baseR.y
                    C.closePath ctx
                    C.fill ctx
                    C.stroke ctx
  -- fade the far (top) end of the highway into the background (matches the app
  -- background colour — black when that setting is on, otherwise 54,59,123)
  let bgFade = if stuff.app.settings.blackBackground then "16,16,22" else "54,59,123"
  fadeGrad <- C.createLinearGradient ctx { x0: rect.x, y0: rect.y, x1: rect.x, y1: rect.y + rect.height * 0.30 }
  C.addColorStop fadeGrad 0.0 ("rgba(" <> bgFade <> ",1.0)")
  C.addColorStop fadeGrad 1.0 ("rgba(" <> bgFade <> ",0.0)")
  C.setGradientFillStyle ctx fadeGrad
  C.fillRect ctx { x: rect.x, y: rect.y, width: rect.width, height: rect.height * 0.30 }
  C.restore ctx
  drawBadgeVertical badge targetX perspWidth stuff
  pure $ targetX + perspWidth + customize.marginWidth

drawDrumsPerspective :: Drums -> C.Rectangle -> Number -> Draw Int
drawDrumsPerspective (Drums drums) rect horizonY stuff = do
  let ctx = stuff.context
      numLanes = case drums.mode of
        Drums5 -> 5.0
        _      -> 4.0
      horizonX = rect.x + rect.width * 0.5
      strikeY = rect.y + rect.height * 0.7
      strikeHeight = rect.height * 0.09
      strikeTop = strikeY - strikeHeight * 0.5
      strikeBottom = strikeY + strikeHeight * 0.5
      viewToHit = Seconds 0.75
      divideSecs (Seconds x) (Seconds y) = x / y
      divideSecsNum (Seconds x) y = Seconds (x / y)
      timesNumSecs x (Seconds y) = Seconds (x * y)
      screenfulPercent = (strikeY - rect.y) / (strikeY - horizonY)
      screenfulFlip = 1.0 / (1.0 - screenfulPercent)
      secsToY secs = let
        timeBeforeHit = secs <> negateDuration stuff.time
        screenfuls = divideSecs timeBeforeHit viewToHit
        fracToHorizon = 1.0 - pow screenfulFlip (negate screenfuls)
        in strikeY - fracToHorizon * (strikeY - horizonY)
      -- following was algebraically reversed from secsToY
      yToSecs y = timesNumSecs (negate $ log ((y - strikeY) / (strikeY - horizonY) + 1.0) / log screenfulFlip) viewToHit <> stuff.time

      strikeWidth = rect.width * ((strikeY - horizonY) / (rect.y + rect.height - horizonY))

      -- Converts from
      -- X (0 is highway left rail, 1 is right rail)
      -- Y (same scale as X at the strike line, but vertical, 0 is floor and positive goes up)
      -- Z (seconds in absolute time)
      -- to real window pixel position.
      xyzToRender o = let
        -- first calculate what output Y is if input Y is 0, using input Z only
        timeBeforeHit = o.z <> negateDuration stuff.time
        screenfuls = divideSecs timeBeforeHit viewToHit
        fracToHorizon = 1.0 - pow screenfulFlip (negate screenfuls) -- 0 at strike, 1 at horizon
        floorY = strikeY - fracToHorizon * (strikeY - horizonY) -- Y in window if input Y is 0
        -- now X, just scale it from the strike width to the computed width
        renderX = horizonX + (o.x - 0.5) * strikeWidth * (1.0 - fracToHorizon)
        renderY = floorY - o.y * strikeWidth * (1.0 - fracToHorizon)
        in {x: renderX, y: renderY}

      line a b = let
        a' = xyzToRender a
        b' = xyzToRender b
        in do
          C.beginPath ctx
          C.moveTo ctx a'.x a'.y
          C.lineTo ctx b'.x b'.y
          C.stroke ctx

      makeRect tl br = let
        tl' = xyzToRender tl
        br' = xyzToRender br
        in C.rect ctx {x: tl'.x, y: tl'.y, width: br'.x - tl'.x, height: br'.y - tl'.y}

      makeCube o = let
        frontTL = xyzToRender {x: o.x1, y: o.y1, z: o.z1}
        frontTR = xyzToRender {x: o.x2, y: o.y1, z: o.z1}
        frontBL = xyzToRender {x: o.x1, y: o.y2, z: o.z1}
        frontBR = xyzToRender {x: o.x2, y: o.y2, z: o.z1}
        backTL = xyzToRender {x: o.x1, y: o.y1, z: o.z2}
        backTR = xyzToRender {x: o.x2, y: o.y1, z: o.z2}
        backBL = xyzToRender {x: o.x1, y: o.y2, z: o.z2}
        backBR = xyzToRender {x: o.x2, y: o.y2, z: o.z2}
        backLeftHidden = frontBL.x <= backBL.x
        backRightHidden = backBR.x <= frontBR.x
        drawFace xy xys = do
          C.beginPath ctx
          C.moveTo ctx xy.x xy.y
          for_ xys \p -> C.lineTo ctx p.x p.y
          C.closePath ctx
          C.stroke ctx
          C.fill ctx
        in do
          C.setStrokeStyle ctx "black"
          C.setLineWidth ctx 2.0
          drawFace frontTL [frontTR, frontBR, frontBL]
          drawFace frontTL [frontTR, backTR, backTL]
          unless backLeftHidden $ drawFace frontTL [frontBL, backBL, backTL]
          unless backRightHidden $ drawFace frontTR [frontBR, backBR, backTR]

      maxSecs = yToSecs $ rect.y - 50.0
      minSecs = yToSecs $ rect.y + rect.height + 50.0
      zoomDesc :: forall v m. (Monad m) => Map.Map Seconds v -> (Seconds -> v -> m Unit) -> m Unit
      zoomDesc = Map.zoomDescDo minSecs maxSecs
      zoomAsc :: forall v m. (Monad m) => Map.Map Seconds v -> (Seconds -> v -> m Unit) -> m Unit
      zoomAsc = Map.zoomAscDo minSecs maxSecs
      railingsX y = let
        inward = rect.width * (0.5 * ((y - horizonY) / (rect.y + rect.height - horizonY)))
        in {left: horizonX - inward, right: horizonX + inward}
  C.save ctx
  C.rect ctx rect
  C.clip ctx
  C.setFillStyle ctx "rgba(255,255,255,0.4)"
  C.setStrokeStyle ctx "black"
  C.setLineWidth ctx 3.0
  C.beginPath ctx
  C.moveTo ctx rect.x (rect.y + rect.height)
  C.lineTo ctx (rect.x + rect.width * 0.5) horizonY
  C.lineTo ctx (rect.x + rect.width) (rect.y + rect.height)
  C.fill ctx
  C.stroke ctx
  do
    let o = railingsX strikeTop
    C.beginPath ctx
    C.moveTo ctx o.left strikeTop
    C.lineTo ctx o.right strikeTop
    C.stroke ctx
  do
    let o = railingsX strikeBottom
    C.beginPath ctx
    C.moveTo ctx o.left strikeBottom
    C.lineTo ctx o.right strikeBottom
    C.stroke ctx
  C.setLineWidth ctx 2.0
  for_ [0.25, 0.5, 0.75] \frac -> do
    C.beginPath ctx
    C.moveTo ctx horizonX horizonY
    C.lineTo ctx (rect.x + rect.width * frac) (rect.y + rect.height)
    C.stroke ctx
  -- notes
  zoomDesc drums.notes \secs evts -> do
    let y = secsToY secs
        o = railingsX y
        isEnergy = case Map.lookupLE secs drums.energy of
          Just {value: bool} -> bool
          Nothing            -> false
    C.setStrokeStyle ctx "black"
    C.setLineWidth ctx $ secsToY (secs <> Seconds (-0.002)) - secsToY (secs <> Seconds 0.002)
    for_ evts \e -> let
      kickColor = case drums.mode of
        Drums5 -> "#af3abc"
        _      -> "#e8ad19"
      fracs = case e of
        Kick     -> {left: 0.0, right: 1.0, color: kickColor, height: 0.02}
        Red      -> {left: 0.0 / numLanes, right: 1.0 / numLanes, color: "#e55050", height: 0.05}
        Rimshot  -> {left: 0.0 / numLanes, right: 1.0 / numLanes, color: "#e55050", height: 0.05}
        YTom     -> {left: 1.0 / numLanes, right: 2.0 / numLanes, color: "#e1ea2c", height: 0.05}
        YCym     -> {left: 1.0 / numLanes, right: 2.0 / numLanes, color: "#e1ea2c", height: 0.05}
        HHOpen   -> {left: 1.0 / numLanes, right: 2.0 / numLanes, color: "#e1ea2c", height: 0.05}
        HHSizzle -> {left: 1.0 / numLanes, right: 2.0 / numLanes, color: "#e1ea2c", height: 0.05}
        HHPedal  -> {left: 1.0 / numLanes, right: 2.0 / numLanes, color: "#e1ea2c", height: 0.05}
        BTom     -> {left: 2.0 / numLanes, right: 3.0 / numLanes, color: "#2c8eea", height: 0.05}
        BCym     -> {left: 2.0 / numLanes, right: 3.0 / numLanes, color: "#2c8eea", height: 0.05}
        GTom     -> {left: (numLanes - 1.0) / numLanes, right: 1.0, color: "#51e84e", height: 0.05}
        GCym     -> {left: (numLanes - 1.0) / numLanes, right: 1.0, color: "#51e84e", height: 0.05}
        OCym     -> {left: 3.0 / numLanes, right: 4.0 / numLanes, color: "#e8ad19", height: 0.05}
      in do
        C.setFillStyle ctx fracs.color
        makeCube
          { x1: fracs.left
          , x2: fracs.right
          , y1: fracs.height
          , y2: 0.0
          , z1: secs <> Seconds (-0.007)
          , z2: secs <> Seconds   0.007
          }
  C.restore ctx
  pure $ round (rect.x + rect.width) + customize.marginWidth

drawDrums :: Drums -> BadgeInfo -> Int -> Draw Int
drawDrums (Drums drums) badge targetX stuff = do
  windowH <- map round $ C.getCanvasHeight stuff.canvas
  let pxToSecsVert px = stuff.pxToSecsVert (windowH - px) <> stuff.time
      secsToPxVert secs = windowH - stuff.secsToPxVert (secs <> negateDuration stuff.time)
      widthFret = customize.widthStandardFret
      numLanes = case drums.mode of
        Drums5 -> 5
        _      -> 4
      widthHighway = numLanes * widthFret + 2
      maxSecs = pxToSecsVert $ stuff.minY - 50
      minSecs = pxToSecsVert $ stuff.maxY + 50
      zoomDesc :: forall v m. (Monad m) => Map.Map Seconds v -> (Seconds -> v -> m Unit) -> m Unit
      zoomDesc = Map.zoomDescDo minSecs maxSecs
      zoomAsc :: forall v m. (Monad m) => Map.Map Seconds v -> (Seconds -> v -> m Unit) -> m Unit
      zoomAsc = Map.zoomAscDo minSecs maxSecs
      targetY = secsToPxVert stuff.time
      handedness n = if stuff.app.settings.leftyFlip then numLanes - 1 - n else n
      drawH = stuff.maxY - stuff.minY
  -- Highway
  setFillStyle customize.highway stuff
  fillRect { x: toNumber targetX, y: toNumber stuff.minY, width: toNumber widthHighway, height: toNumber drawH } stuff
  -- Solo highway
  setFillStyle customize.highwaySolo stuff
  let startsAsSolo = case Map.lookupLE minSecs drums.solo of
        Nothing           -> false
        Just { value: v } -> v
      soloEdges
        = L.fromFoldable
        $ cons (Tuple minSecs startsAsSolo)
        $ flip snoc (Tuple maxSecs false)
        $ Map.doTupleArray (zoomAsc drums.solo)
      drawSolos L.Nil            = pure unit
      drawSolos (L.Cons _ L.Nil) = pure unit
      drawSolos (L.Cons (Tuple s1 b1) rest@(L.Cons (Tuple s2 _) _)) = do
        let y1 = secsToPxVert s1
            y2 = secsToPxVert s2
            dividers2 = map (\i -> i * widthFret + 2) $ range 0 $ case drums.mode of
              Drums5 -> 4
              _      -> 3
        when b1 $ for_ dividers2 \offsetX -> do
          fillRect { x: toNumber $ targetX + offsetX, y: toNumber y2, width: toNumber $ widthFret - 2, height: toNumber $ y1 - y2 } stuff
        drawSolos rest
  drawSolos soloEdges
  -- Solo edges
  zoomDesc drums.solo \secs _ -> do
    let y = secsToPxVert secs
    setFillStyle customize.highwaySoloEdge stuff
    fillRect { x: toNumber targetX, y: toNumber y, width: toNumber widthHighway, height: 1.0 } stuff
  -- Beats
  drawBeats secsToPxVert
    { x: targetX
    , width: widthHighway
    , minSecs: minSecs
    , maxSecs: maxSecs
    } stuff
  -- Railings
  setFillStyle customize.highwayRailing stuff
  let dividers0 = map (\i -> i * widthFret    ) $ range 0 numLanes
      dividers1 = map (\i -> i * widthFret + 1) $ range 0 numLanes
  for_ dividers0 \offsetX -> do
    fillRect { x: toNumber $ targetX + offsetX, y: toNumber stuff.minY, width: 1.0, height: toNumber drawH } stuff
  setFillStyle customize.highwayDivider stuff
  for_ dividers1 \offsetX -> do
    fillRect { x: toNumber $ targetX + offsetX, y: toNumber stuff.minY, width: 1.0, height: toNumber drawH } stuff
  -- Lanes
  let lanes =
        -- TODO kick
        [ {x: handedness 0              * widthFret + 2, gem: Red     }
        , {x: handedness 0              * widthFret + 2, gem: Rimshot }
        , {x: handedness 1              * widthFret + 2, gem: HHOpen  }
        , {x: handedness 1              * widthFret + 2, gem: HHSizzle}
        , {x: handedness 1              * widthFret + 2, gem: HHPedal }
        , {x: handedness 1              * widthFret + 2, gem: YCym    }
        , {x: handedness 1              * widthFret + 2, gem: YTom    }
        , {x: handedness 2              * widthFret + 2, gem: BCym    }
        , {x: handedness 2              * widthFret + 2, gem: BTom    }
        , {x: handedness 3              * widthFret + 2, gem: OCym    }
        , {x: handedness (numLanes - 1) * widthFret + 2, gem: GCym    }
        , {x: handedness (numLanes - 1) * widthFret + 2, gem: GTom    }
        ]
  for_ lanes \{x: offsetX, gem: gem} -> let
    thisLane = Map.union drums.bre
      $ fromMaybe Map.empty $ Map.lookup gem drums.lanes
    startsAsLane = case Map.lookupLE minSecs thisLane of
      Nothing           -> false
      Just { value: v } -> v
    laneEdges
      = L.fromFoldable
      $ cons (Tuple minSecs startsAsLane)
      $ flip snoc (Tuple maxSecs false)
      $ Map.doTupleArray (zoomAsc thisLane)
    drawLanes L.Nil            = pure unit
    drawLanes (L.Cons _ L.Nil) = pure unit
    drawLanes (L.Cons (Tuple s1 b1) rest@(L.Cons (Tuple s2 _) _)) = do
      let y1 = secsToPxVert s1
          y2 = secsToPxVert s2
      when b1 $ drawLane
        { x: targetX + offsetX
        , y: y2
        , width: widthFret - 2
        , height: y1 - y2
        } stuff
      drawLanes rest
    in drawLanes laneEdges
  -- Target
  drawImage image_highway_target_red    (toNumber $ targetX + 0 * widthFret + 1) (toNumber targetY - 5.0) stuff
  drawImage image_highway_target_yellow (toNumber $ targetX + 1 * widthFret + 1) (toNumber targetY - 5.0) stuff
  drawImage image_highway_target_blue   (toNumber $ targetX + 2 * widthFret + 1) (toNumber targetY - 5.0) stuff
  case drums.mode of
    Drums5 -> do
      drawImage image_highway_target_orange (toNumber $ targetX + 3 * widthFret + 1) (toNumber targetY - 5.0) stuff
      drawImage image_highway_target_green  (toNumber $ targetX + 4 * widthFret + 1) (toNumber targetY - 5.0) stuff
    _ -> do
      drawImage image_highway_target_green  (toNumber $ targetX + 3 * widthFret + 1) (toNumber targetY - 5.0) stuff
  -- Kick notes
  let imgKick   = case drums.mode of
        Drums5 -> image_gem_open
        _      -> image_gem_kick
      imgKickOD = case drums.mode of
        Drums5 -> image_gem_open_energy
        _      -> image_gem_kick_energy
  zoomDesc drums.notes \secs evts -> do
    let futureSecs = secToNum $ secs <> negateDuration stuff.time
    if stuff.app.settings.autoplay && futureSecs <= 0.0
      then do
        -- note is in the past or being hit now
        if (-0.1) < futureSecs
          then do
            let opacity = (futureSecs + 0.1) / 0.05
                kick = do
                  case drums.mode of
                    Drums5 -> setFillStyle (customize.sustainPurple.hit opacity) stuff
                    _      -> setFillStyle (customize.sustainOrange.hit opacity) stuff
                  fillRect { x: toNumber $ targetX + 0 * widthFret + 2, y: toNumber $ targetY - 5, width: toNumber $ numLanes * widthFret - 1, height: 1.0 } stuff
                  fillRect { x: toNumber $ targetX + 0 * widthFret + 2, y: toNumber $ targetY + 4, width: toNumber $ numLanes * widthFret - 1, height: 1.0 } stuff
            for_ evts \e -> case e of
              Kick -> kick
              _    -> pure unit
          else pure unit
      else do
        -- note is in the future
        let y = secsToPxVert secs
            isEnergy = case Map.lookupLE secs drums.energy of
              Just {value: bool} -> bool
              Nothing            -> false
        for_ evts \e -> case e of
          Kick -> drawImage
            (if isEnergy then imgKickOD else imgKick)
            (toNumber $ targetX + 0 * widthFret + 1)
            (toNumber $ y - 3) stuff
          _ -> pure unit
  -- Hand notes
  zoomDesc drums.notes \secs evts -> do
    let futureSecs = secToNum $ secs <> negateDuration stuff.time
    if stuff.app.settings.autoplay && futureSecs <= 0.0
      then do
        -- note is in the past or being hit now
        if (-0.1) < futureSecs
          then do
            let opacity = (futureSecs + 0.1) / 0.05
                red = do
                  setFillStyle (customize.sustainRed.hit opacity) stuff
                  fillRect { x: toNumber $ targetX + 0 * widthFret + 2, y: toNumber $ targetY - 4, width: toNumber $ widthFret - 1, height: 8.0 } stuff
                yellow = do
                  setFillStyle (customize.sustainYellow.hit opacity) stuff
                  fillRect { x: toNumber $ targetX + 1 * widthFret + 2, y: toNumber $ targetY - 4, width: toNumber $ widthFret - 1, height: 8.0 } stuff
                blue = do
                  setFillStyle (customize.sustainBlue.hit opacity) stuff
                  fillRect { x: toNumber $ targetX + 2 * widthFret + 2, y: toNumber $ targetY - 4, width: toNumber $ widthFret - 1, height: 8.0 } stuff
                orange = do
                  setFillStyle (customize.sustainOrange.hit opacity) stuff
                  fillRect { x: toNumber $ targetX + 3 * widthFret + 2, y: toNumber $ targetY - 4, width: toNumber $ widthFret - 1, height: 8.0 } stuff
                green = do
                  setFillStyle (customize.sustainGreen.hit opacity) stuff
                  fillRect { x: toNumber $ targetX + (numLanes - 1) * widthFret + 2, y: toNumber $ targetY - 4, width: toNumber $ widthFret - 1, height: 8.0 } stuff
                red' = if stuff.app.settings.leftyFlip then green else red
                yellow' = if stuff.app.settings.leftyFlip
                  then case drums.mode of
                    Drums5 -> orange
                    _      -> blue
                  else yellow
                blue' = if stuff.app.settings.leftyFlip
                  then case drums.mode of
                    Drums5 -> blue
                    _      -> yellow
                  else blue
                orange' = if stuff.app.settings.leftyFlip then yellow else orange
                green' = if stuff.app.settings.leftyFlip then red else green
            for_ evts \e -> case e of
              Kick     -> pure unit
              Red      -> red'
              Rimshot  -> red'
              HHOpen   -> yellow'
              HHSizzle -> yellow'
              HHPedal  -> yellow'
              YCym     -> yellow'
              YTom     -> yellow'
              BCym     -> blue'
              BTom     -> blue'
              OCym     -> orange'
              GCym     -> green'
              GTom     -> green'
          else pure unit
      else do
        -- note is in the future
        let y = secsToPxVert secs
            isEnergy = case Map.lookupLE secs drums.energy of
              Just {value: bool} -> bool
              Nothing            -> false
        for_ evts \e -> case e of
          Kick -> pure unit
          Red -> drawImage
            (if isEnergy then image_gem_energy else if stuff.app.settings.leftyFlip then image_gem_green else image_gem_red)
            (toNumber $ targetX + handedness 0 * widthFret + 1)
            (toNumber $ y - 5) stuff
          Rimshot -> drawImage
            (if isEnergy then image_gem_energy_rimshot else if stuff.app.settings.leftyFlip then image_gem_green_rimshot else image_gem_red_rimshot)
            (toNumber $ targetX + handedness 0 * widthFret + 1)
            (toNumber $ y - 5) stuff
          YTom -> drawImage
            (if isEnergy then image_gem_energy else if stuff.app.settings.leftyFlip
              then case drums.mode of
                Drums5 -> image_gem_orange
                _      -> image_gem_blue
              else image_gem_yellow)
            (toNumber $ targetX + handedness 1 * widthFret + 1)
            (toNumber $ y - 5) stuff
          YCym -> drawImage
            (if isEnergy then image_gem_energy_cymbal else if stuff.app.settings.leftyFlip
              then case drums.mode of
                Drums5 -> image_gem_orange_cymbal
                _      -> image_gem_blue_cymbal
              else image_gem_yellow_cymbal)
            (toNumber $ targetX + handedness 1 * widthFret + 1)
            (toNumber $ y - 8) stuff
          HHOpen -> drawImage
            (if isEnergy then image_gem_energy_hhopen else if stuff.app.settings.leftyFlip
              then image_gem_blue_hhopen
              else image_gem_yellow_hhopen)
            (toNumber $ targetX + handedness 1 * widthFret + 1)
            (toNumber $ y - 8) stuff
          HHSizzle -> drawImage
            (if isEnergy then image_gem_energy_hhclosed else if stuff.app.settings.leftyFlip
              then image_gem_blue_hhclosed
              else image_gem_yellow_hhclosed)
            (toNumber $ targetX + handedness 1 * widthFret + 1)
            (toNumber $ y - 8) stuff
          HHPedal -> drawImage
            (if isEnergy then image_gem_energy_hhpedal else if stuff.app.settings.leftyFlip
              then image_gem_blue_hhpedal
              else image_gem_yellow_hhpedal)
            (toNumber $ targetX + handedness 1 * widthFret + 1)
            (toNumber $ y - 8) stuff
          BTom -> drawImage
            (if isEnergy then image_gem_energy else if stuff.app.settings.leftyFlip
              then case drums.mode of
                Drums5 -> image_gem_blue
                _      -> image_gem_yellow
              else image_gem_blue)
            (toNumber $ targetX + handedness 2 * widthFret + 1)
            (toNumber $ y - 5) stuff
          BCym -> drawImage
            (if isEnergy then image_gem_energy_cymbal else if stuff.app.settings.leftyFlip
              then case drums.mode of
                Drums5 -> image_gem_blue_cymbal
                _      -> image_gem_yellow_cymbal
              else image_gem_blue_cymbal)
            (toNumber $ targetX + handedness 2 * widthFret + 1)
            (toNumber $ y - 8) stuff
          OCym -> drawImage
            (if isEnergy then image_gem_energy_cymbal else if stuff.app.settings.leftyFlip then image_gem_yellow_cymbal else image_gem_orange_cymbal)
            (toNumber $ targetX + handedness 3 * widthFret + 1)
            (toNumber $ y - 8) stuff
          GTom -> drawImage
            (if isEnergy then image_gem_energy else if stuff.app.settings.leftyFlip then image_gem_red else image_gem_green)
            (toNumber $ targetX + handedness (numLanes - 1) * widthFret + 1)
            (toNumber $ y - 5) stuff
          GCym -> drawImage
            (if isEnergy then image_gem_energy_cymbal else if stuff.app.settings.leftyFlip then image_gem_red_cymbal else image_gem_green_cymbal)
            (toNumber $ targetX + handedness (numLanes - 1) * widthFret + 1)
            (toNumber $ y - 8) stuff
  -- Draw badge below target
  drawBadgeVertical badge targetX widthHighway stuff
  -- Return targetX of next track
  pure $ targetX + widthHighway + customize.marginWidth
