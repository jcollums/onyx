module Draw.Five (drawFiveFast, drawFiveP) where

import           Prelude

import           Data.Array              (cons, range, snoc)
import           Data.Foldable           (for_, any)
import           Data.Int                (round, toNumber)
import           Data.List               as L
import           Data.Maybe              (Maybe (..), isJust, isNothing)
import           Data.Time.Duration      (Seconds (..), negateDuration)
import           Data.Tuple              (Tuple (..))
import           Graphics.Canvas         as C

import           Draw.Common             (Draw, drawImage, drawLaneCap, drawLaneBody, fillRect,
                                          secToNum, setFillStyle, drawBeats, BadgeInfo, drawBadgeVertical)
import           Draw.Perspective        (perspBox, perspCube, perspLine, strikePadPath, clipHighway, perspBand, perspColBand)
import           Images
import           OnyxMap                 as Map
import           Song
import           Style                   (customize)
import Data.Newtype (unwrap)

drawFiveFast :: FiveFast -> BadgeInfo -> Int -> Draw Int
drawFiveFast ff badge targetX stuff = do
  windowH <- map round $ C.getCanvasHeight stuff.canvas
  let pxToSecsVert px = stuff.pxToSecsVert (windowH - px) <> stuff.time
      secsToPxVert secs = windowH - stuff.secsToPxVert (secs <> negateDuration stuff.time)
      widthFret = customize.widthStandardFret
      widthHighway = 5 * widthFret + 2
      maxSecs = pxToSecsVert $ stuff.minY - 50
      minSecs = pxToSecsVert $ stuff.maxY + 50
      zoomAsc  = addMax $ addMin $ L.fromFoldable $ Map.doTupleArray (Map.zoomAscDo minSecs maxSecs ff)
      zoomDesc = L.reverse zoomAsc

      addMin L.Nil = let
        s = case Map.lookupLE minSecs ff of
          Nothing -> emptyFiveState
          Just o -> extendFive _.future o.value
        in L.Cons (Tuple minSecs s) L.Nil
      addMin xs@(L.Cons (Tuple _ fs) _) = L.Cons (Tuple minSecs (extendFive _.past fs)) xs

      addMax (L.Cons t@(Tuple _ fs) L.Nil) = L.Cons t $ L.Cons (Tuple maxSecs (extendFive _.future fs)) L.Nil
      addMax (L.Cons t rest) = L.Cons t $ addMax rest
      addMax L.Nil = let
        s = case Map.lookupGE maxSecs ff of
          Nothing -> emptyFiveState
          Just o -> extendFive _.past o.value
        in L.Cons (Tuple maxSecs s) L.Nil

      targetY = secsToPxVert stuff.time
      handedness n = if stuff.app.settings.leftyFlip then 4 - n else n
      drawH = stuff.maxY - stuff.minY

  -- Highway
  setFillStyle customize.highway stuff
  fillRect { x: toNumber targetX, y: toNumber stuff.minY, width: toNumber $ widthFret * 5 + 2, height: toNumber drawH } stuff
  -- Solo highway
  setFillStyle customize.highwaySolo stuff
  let drawSolos (L.Cons (Tuple s1 (FiveState fs1)) rest@(L.Cons (Tuple s2 _) _)) = do
        when fs1.solo.future do
          let y1 = secsToPxVert s1
              y2 = secsToPxVert s2
          for_ (map (\i -> i * widthFret + 2) $ range 0 4) \offsetX -> do
            fillRect { x: toNumber $ targetX + offsetX, y: toNumber y2, width: toNumber $ customize.widthStandardFret - 2, height: toNumber $ y1 - y2 } stuff
        drawSolos rest
      drawSolos _ = pure unit
  drawSolos zoomAsc
  -- Solo edges
  for_ zoomAsc \(Tuple secs (FiveState fs)) -> when fs.solo.now do
    let y = secsToPxVert secs
    setFillStyle customize.highwaySoloEdge stuff
    fillRect { x: toNumber targetX, y: toNumber y, width: toNumber widthHighway, height: 1.0 } stuff
  -- Beats
  -- TODO zoom into the beats map only once for all highways
  drawBeats secsToPxVert
    { x: targetX
    , width: widthHighway
    , minSecs: minSecs
    , maxSecs: maxSecs
    } stuff
  -- Railings
  setFillStyle customize.highwayRailing stuff
  for_ (map (\i -> i * widthFret) $ range 0 5) \offsetX -> do
    fillRect { x: toNumber $ targetX + offsetX, y: toNumber stuff.minY, width: 1.0, height: toNumber drawH } stuff
  setFillStyle customize.highwayDivider stuff
  for_ (map (\i -> i * widthFret + 1) $ range 0 5) \offsetX -> do
    fillRect { x: toNumber $ targetX + offsetX, y: toNumber stuff.minY, width: 1.0, height: toNumber drawH } stuff
  -- Info for fret-specific stuff
  let colors =
        [ { c: _.open  , lane: _.open  , x:            0 * widthFret + 1, strum: image_gem_open  , hopo: image_gem_open_hopo, tap: image_gem_open_tap
          , shades: customize.sustainPurple, open: true, target: Nothing
          }
        , { c: _.green , lane: _.green , x: handedness 0 * widthFret + 1, strum: image_gem_green , hopo: image_gem_green_hopo, tap: image_gem_green_tap
          , shades: customize.sustainGreen, open: false, target: Just image_highway_target_green
          }
        , { c: _.red   , lane: _.red   , x: handedness 1 * widthFret + 1, strum: image_gem_red   , hopo: image_gem_red_hopo, tap: image_gem_red_tap
          , shades: customize.sustainRed, open: false, target: Just image_highway_target_red
          }
        , { c: _.yellow, lane: _.yellow, x: handedness 2 * widthFret + 1, strum: image_gem_yellow, hopo: image_gem_yellow_hopo, tap: image_gem_yellow_tap
          , shades: customize.sustainYellow, open: false, target: Just image_highway_target_yellow
          }
        , { c: _.blue  , lane: _.blue  , x: handedness 3 * widthFret + 1, strum: image_gem_blue  , hopo: image_gem_blue_hopo, tap: image_gem_blue_tap
          , shades: customize.sustainBlue, open: false, target: Just image_highway_target_blue
          }
        , { c: _.orange, lane: _.orange, x: handedness 4 * widthFret + 1, strum: image_gem_orange, hopo: image_gem_orange_hopo, tap: image_gem_orange_tap
          , shades: customize.sustainOrange, open: false, target: Just image_highway_target_orange
          }
        ]
  -- Lanes
  for_ colors \{x: offsetX, lane: gem, open: isOpen, target: target} -> let
    goCap xs@(L.Cons (Tuple s1 (FiveState fs1)) _) = do
      let this = gem $ unwrap fs1.lanes
          past   = this.past   || (not isOpen && fs1.bre.past  )
          future = this.future || (not isOpen && fs1.bre.future)
      when (past /= future) $ drawLaneCap
        { x: targetX + offsetX + 1 + if isOpen then 1 * widthFret else 0
        , y: secsToPxVert s1
        , width: widthFret - 2 + if isOpen then 2 * widthFret else 0
        } stuff
      goBody xs
    goCap L.Nil = pure unit
    goBody (L.Cons (Tuple s1 (FiveState fs1)) rest@(L.Cons (Tuple s2 _) _)) = do
      when ((gem $ unwrap fs1.lanes).future || (fs1.bre.future && not isOpen)) let
        y1 = secsToPxVert s1
        y2 = secsToPxVert s2
        in drawLaneBody
          { x: targetX + offsetX + 1 + if isOpen then 1 * widthFret else 0
          , y: y2
          , width: widthFret - 2 + if isOpen then 2 * widthFret else 0
          , height: y1 - y2
          } stuff
      goCap rest
    goBody xs = goCap $ L.drop 1 xs
    in goCap zoomAsc
  -- Target
  for_ colors \{x: offsetX, target: targetImage} -> case targetImage of
    Just img -> drawImage img (toNumber $ targetX + offsetX) (toNumber targetY - 5.0) stuff
    Nothing  -> pure unit
  -- Sustains
  for_ colors \{ c: getColor, x: offsetX, shades: normalShades, open: isOpen } -> do
    let offsetX' = if isOpen then 1 * widthFret + 1 else offsetX
        hitAtY = if stuff.app.settings.autoplay then targetY else stuff.maxY + 50
        drawSustainBlock ystart yend energy = when (ystart < hitAtY || yend < hitAtY) do
          let ystart' = min ystart hitAtY
              yend'   = min yend   hitAtY
              sustaining = stuff.app.settings.autoplay && (targetY < ystart || targetY < yend)
              shades = if energy
                then customize.sustainEnergy
                else normalShades
              h = yend' - ystart' + 1
              extraWidth = if isOpen then 2 * widthFret else 0
          setFillStyle customize.sustainBorder stuff
          fillRect { x: toNumber $ targetX + offsetX' + 14, y: toNumber ystart', width: 1.0, height: toNumber h } stuff
          fillRect { x: toNumber $ targetX + offsetX' + 22 + extraWidth, y: toNumber ystart', width: 1.0, height: toNumber h } stuff
          setFillStyle shades.light stuff
          fillRect { x: toNumber $ targetX + offsetX' + 15, y: toNumber ystart', width: 1.0, height: toNumber h } stuff
          setFillStyle shades.normal stuff
          fillRect { x: toNumber $ targetX + offsetX' + 16, y: toNumber ystart', width: 5.0 + toNumber extraWidth, height: toNumber h } stuff
          setFillStyle shades.dark stuff
          fillRect { x: toNumber $ targetX + offsetX' + 21 + extraWidth, y: toNumber ystart', width: 1.0, height: toNumber h } stuff
          when sustaining do
            setFillStyle shades.light stuff
            fillRect { x: toNumber $ targetX + offsetX' + 1, y: toNumber $ targetY - 4, width: toNumber $ widthFret - 1 + extraWidth, height: 8.0 } stuff
        drawSustains (L.Cons (Tuple s1 (FiveState fs1)) rest@(L.Cons (Tuple s2 _) _)) = do
          case (getColor $ unwrap fs1.notes).future of
            Nothing -> pure unit
            Just energy -> drawSustainBlock (secsToPxVert s2) (secsToPxVert s1) energy
          drawSustains rest
        drawSustains _ = pure unit
    drawSustains zoomAsc
  -- Sustain endings (draw these first in case a sustain goes right up to next note)
  for_ colors \{ c: getColor, x: offsetX, open: isOpen } -> do
    setFillStyle customize.sustainBorder stuff
    for_ zoomDesc \(Tuple secs (FiveState fs)) -> do
      let o = getColor $ unwrap fs.notes
      when (isJust o.past && isNothing o.future) do
        let futureSecs = secToNum $ secs <> negateDuration stuff.time
            trailX = if isOpen then 1 * widthFret + 1 else offsetX
        if stuff.app.settings.autoplay && futureSecs <= 0.0
          then pure unit -- note is in the past or being hit now
          else fillRect
            { x: toNumber $ targetX + trailX + 14
            , y: toNumber $ secsToPxVert secs
            , width: toNumber $ if isOpen then 9 + 2 * widthFret else 9
            , height: 1.0
            } stuff
  -- Notes
  for_ colors \{ c: getColor, x: offsetX, strum: strumImage, hopo: hopoImage, tap: tapImage, shades: shades, open: isOpen } -> do
    for_ zoomDesc \(Tuple secs (FiveState fs)) -> case (getColor $ unwrap fs.notes).now of
      Nothing -> pure unit
      Just sht -> do
        let futureSecs = secToNum $ secs <> negateDuration stuff.time
            trailX = if isOpen then 1 * widthFret + 1 else offsetX
            extraWidth = if isOpen then 2 * widthFret else 0
        if stuff.app.settings.autoplay && futureSecs <= 0.0
          then do
            -- note is in the past or being hit now
            if (-0.1) < futureSecs
              then do
                setFillStyle (shades.hit $ (futureSecs + 0.1) / 0.05) stuff
                fillRect { x: toNumber $ targetX + trailX + 1, y: toNumber $ targetY - 4, width: toNumber $ widthFret - 1 + extraWidth, height: 8.0 } stuff
              else pure unit
          else do
            let y = secsToPxVert secs
                isEnergy = fs.energy.future
                img = case sht of
                  Strum -> if isEnergy then (if isOpen then image_gem_open_energy      else image_gem_energy     ) else strumImage
                  HOPO  -> if isEnergy then (if isOpen then image_gem_open_energy_hopo else image_gem_energy_hopo) else hopoImage
                  Tap   -> if isEnergy then (if isOpen then image_gem_open_energy_tap  else image_gem_energy_tap ) else tapImage
                x' = targetX + offsetX
                y' = if isOpen then y - 3 else y - 5
            drawImage img (toNumber x') (toNumber y') stuff
  -- Draw badge below target
  drawBadgeVertical badge targetX widthHighway stuff
  -- Return targetX of next track
  pure $ targetX + widthHighway + customize.marginWidth

-- | 3D perspective version of the 5-fret highway: a sloped trapezoid where
-- | notes grow as they approach the strike line.
drawFiveP :: FiveFast -> BadgeInfo -> Int -> Draw Int
drawFiveP ff badge targetX stuff = do
  let ctx = stuff.context
      perspWidth = stuff.track3DWidth
      -- this track's perspective column: `perspWidth` wide, strike line 0.78 of
      -- the way down the box (most of the highway is the approach, a sliver is
      -- past the line), top clamped to track3DTop (the gap below the vocal area).
      p = perspBox targetX perspWidth stuff.track3DTop stuff.maxY 0.78 stuff.time
      rect = p.rect
      bottomY = rect.y + rect.height
      -- mirror lane order 0..4 for left-handed players
      handedness n = if stuff.app.settings.leftyFlip then 4 - n else n
      -- One fret descriptor. `l`/`r` are normalized lane edges (0 = left rail,
      -- 1 = right rail, measured at the strike line); the ±0.04 insets keep the
      -- gem off the lane dividers. `fill` is the gem colour, `shades` the
      -- sustain-tail colour ramp.
      -- `get` reads the notes map, `lane` the freeform-lanes map — kept as
      -- separate fields (with separate accessor literals) because a record field
      -- accessor monomorphizes to its first use, so one field cannot index both
      -- FiveEach (SustainOD ..) and FiveEach SustainBool.
      mkFret get lane i fill shades = let li = handedness i in
        { get: get, lane: lane, l: toNumber li / 5.0 + 0.04, r: toNumber (li + 1) / 5.0 - 0.04, fill: fill, isOpen: false, shades: shades }
      -- standard fret gem colours (matching the 2D gem images); open spans the
      -- full width (l 0.05 .. r 0.95) and is purple
      colors =
        [ { get: _.open,   lane: _.open,   l: 0.05, r: 0.95, fill: "#b14fd6", isOpen: true, shades: customize.sustainPurple }
        , mkFret _.green  _.green  0 "#51e84e" customize.sustainGreen
        , mkFret _.red    _.red    1 "#e55050" customize.sustainRed
        , mkFret _.yellow _.yellow 2 "#e1ea2c" customize.sustainYellow
        , mkFret _.blue   _.blue   3 "#2c8eea" customize.sustainBlue
        , mkFret _.orange _.orange 4 "#e8ad19" customize.sustainOrange
        ]
      energyFill = "#6cf7c6" -- cyan: overrides the gem colour while star power is active
      energyLit  = "#a5fae0" -- lightened cyan for a held energy (overdrive) tail
      -- padded ascending list of states across the visible range (for sustains)
      zoomAsc = addMax $ addMin $ L.fromFoldable $ Map.doTupleArray (Map.zoomAscDo p.minSecs p.maxSecs ff)
      zoomDesc = L.reverse zoomAsc
      addMin L.Nil = let
        s = case Map.lookupLE p.minSecs ff of
          Nothing -> emptyFiveState
          Just o  -> extendFive _.future o.value
        in L.Cons (Tuple p.minSecs s) L.Nil
      addMin xs@(L.Cons (Tuple _ fs) _) = L.Cons (Tuple p.minSecs (extendFive _.past fs)) xs
      -- extend the last state up to maxSecs so a tail whose end is off the top
      -- still draws continuously from its head (no "pop in")
      addMax (L.Cons t@(Tuple _ fs) L.Nil) = L.Cons t $ L.Cons (Tuple p.maxSecs (extendFive _.future fs)) L.Nil
      addMax (L.Cons t rest) = L.Cons t $ addMax rest
      addMax L.Nil = L.Nil
  C.save ctx
  clipHighway ctx p
  -- Highway surface drawn back-to-front. The structural greys brighten with
  -- visual priority: floor rgb(38,38,50) (darkest) < lane dividers rgb(72,72,92)
  -- < side rails rgb(150,151,170) < strike line rgb(220,220,235) (brightest).
  -- highway floor (trapezoid: narrow at the far railings, wide at the bottom)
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
  for_ (range 1 4) \i -> perspLine ctx p
    { x: toNumber i / 5.0, y: 0.0, z: p.minSecs }
    { x: toNumber i / 5.0, y: 0.0, z: p.maxSecs }
  -- rails
  C.setStrokeStyle ctx "rgb(150,151,170)"
  C.setLineWidth ctx 2.0
  for_ [0.0, 1.0] \x -> perspLine ctx p
    { x: x, y: 0.0, z: p.minSecs }
    { x: x, y: 0.0, z: p.maxSecs }
  -- freeform lanes (trill/tremolo/roll, and BRE over all frets): a grey band on
  -- the floor under the notes, matching 2D's drawLane
  for_ colors \col -> do
    let laneL = if col.isOpen then 0.04 else col.l
        laneR = if col.isOpen then 0.96 else col.r
        goLane (L.Cons (Tuple s1 (FiveState fs1)) rest@(L.Cons (Tuple s2 _) _)) = do
          let active = (col.lane $ unwrap fs1.lanes).future || (not col.isOpen && fs1.bre.future)
          when active $ perspColBand ctx p laneL laneR s1 s2 customize.freeformLane
          goLane rest
        goLane _ = pure unit
    goLane zoomAsc
  -- solo highlight
  let goSolo (L.Cons (Tuple ss1 (FiveState sfs)) srest@(L.Cons (Tuple ss2 _) _)) = do
        when sfs.solo.future $ perspBand ctx p ss1 ss2 "rgba(91,137,185,0.3)"
        goSolo srest
      goSolo _ = pure unit
  goSolo zoomAsc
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
      -- does this chart contain open notes at all? (open notes are optional in
      -- 5-fret, so the purple strike-zone treatment is only added when present)
      hasOpen = any (\(FiveState fs) -> isJust (unwrap fs.notes).open.now) ff
      -- is the open note being auto-hit right now? true for a head within the
      -- last 0.1s, and stays true while an open sustain is being held (so the
      -- under-pad purple flash persists through the hold, like a head hit)
      openHitting = stuff.app.settings.autoplay &&
        ( any (\(Tuple _ (FiveState fs)) -> isJust (unwrap fs.notes).open.now)
              (Map.doTupleArray (Map.zoomAscDo (stuff.time <> Seconds (-0.1)) stuff.time ff))
          || case Map.lookupLE stuff.time ff of
               Just { value: FiveState fs } -> isJust (unwrap fs.notes).open.future
               _                            -> false )
  -- open auto-hit: light the whole strike zone purple (the open note's colour),
  -- drawn UNDER the pads so the area the strike line occupies flashes but the
  -- fret pads stay on top
  when openHitting $ perspBand ctx p zNear zFar "rgba(177,79,214,0.7)"
  -- fret targets: flat pads on the floor at the strike, sized to look square
  C.setStrokeStyle ctx "black"
  C.setLineWidth ctx 1.0
  for_ colors \col -> when (not col.isOpen) do
    C.setFillStyle ctx col.fill
    strikePadPath ctx p col.l col.r
    C.fill ctx
    C.stroke ctx
  -- purple highlight lines bracketing the strike zone (far/top + near/bottom
  -- edge), only when the chart actually has open notes
  when hasOpen do
    C.setStrokeStyle ctx "#b14fd6"
    C.setLineWidth ctx 2.0
    C.beginPath ctx
    C.moveTo ctx ztl.x ztl.y
    C.lineTo ctx ztr.x ztr.y
    C.stroke ctx
    C.beginPath ctx
    C.moveTo ctx zbl.x zbl.y
    C.lineTo ctx zbr.x zbr.y
    C.stroke ctx
  -- sustains (drawn under the note cubes): clamp to the strike when autoplaying,
  -- and light the tail up while it is being held
  let autoplay = stuff.app.settings.autoplay
  for_ colors \col -> do
    -- tail = a low cube (0.05 tall) down the centre of the lane, 60% of the lane
    -- wide (half-width hw = 0.30 of the lane), running from the note (z1) to its end (z2)
    let cx = (col.l + col.r) / 2.0
        hw = (col.r - col.l) * 0.30
        goSus (L.Cons (Tuple s1 (FiveState fs1)) rest@(L.Cons (Tuple s2 _) _)) = do
          case (col.get $ unwrap fs1.notes).future of
            Nothing -> pure unit
            Just energy -> do
              let s1' = if autoplay then max s1 stuff.time else s1
                  held = autoplay && s1 <= stuff.time && stuff.time < s2
                  tailRec = { x1: cx - hw, x2: cx + hw, y1: 0.05, y2: 0.0, z1: s1', z2: s2 }
              when (s1' < s2) do
                C.setStrokeStyle ctx "black"
                C.setLineWidth ctx 1.5
                C.setFillStyle ctx (if energy then (if held then energyLit else energyFill) else if held then col.shades.light else col.fill)
                perspCube ctx p tailRec
                -- brighten the held tail a touch
                when (held && not energy) do
                  C.setFillStyle ctx "rgba(255,255,255,0.3)"
                  perspCube ctx p tailRec
              -- keep the fret pad lit while held; open notes instead rely on the
              -- purple strike-zone flash (kept lit via openHitting), matching the
              -- look of a non-sustained open hit rather than a bar over the pads
              when (held && not col.isOpen) do
                C.setFillStyle ctx col.shades.light
                strikePadPath ctx p col.l col.r
                C.fill ctx
          goSus rest
        goSus _ = pure unit
    goSus zoomAsc
  -- notes (far to near so nearer notes draw on top); strike-zone hits light up
  for_ zoomDesc \(Tuple secs (FiveState fs)) -> for_ colors \col ->
    case (col.get $ unwrap fs.notes).now of
      Nothing -> pure unit
      Just sht -> do
        let futureSecs = secToNum $ secs <> negateDuration stuff.time
        if stuff.app.settings.autoplay && futureSecs <= 0.0
          then when ((-0.1) < futureSecs && not col.isOpen) do
            -- being hit now: flash this lane's pad (fades out). Open notes flash
            -- the whole strike zone purple instead, drawn under the pads above.
            C.setFillStyle ctx (col.shades.hit $ (futureSecs + 0.1) / 0.05)
            strikePadPath ctx p col.l col.r
            C.fill ctx
          else do
            -- the gem is a cube spanning the lane (x col.l..col.r), 0.09 tall in
            -- highway units (y2 0 = floor), and ±0.012 s thick in z so it has a
            -- visible front and back face. Strum = full cube; HOPO/Tap inset smaller.
            let isEnergy = fs.energy.future
                z1 = secs <> Seconds (-0.012)
                z2 = secs <> Seconds 0.012
            C.setFillStyle ctx (if isEnergy then energyFill else col.fill)
            case sht of
              Strum -> do
                C.setStrokeStyle ctx "black"
                C.setLineWidth ctx 1.5
                perspCube ctx p { x1: col.l, x2: col.r, y1: 0.09, y2: 0.0, z1: z1, z2: z2 }
              Tap -> do
                -- tap: drawn exactly like a HOPO (smaller, light border, white
                -- top); the only distinguishing feature is the transparency
                let inset = (col.r - col.l) * 0.24
                    ol = col.l + inset
                    orr = col.r - inset
                    rec = { x1: ol, x2: orr, y1: 0.06, y2: 0.0, z1: z1, z2: z2 }
                C.setGlobalAlpha ctx 0.5
                C.setStrokeStyle ctx "rgb(200,200,200)"
                C.setLineWidth ctx 1.5
                perspCube ctx p rec
                -- white top surface
                let tfl = p.xyzToRender { x: ol,  y: 0.06, z: z1 }
                    tfr = p.xyzToRender { x: orr, y: 0.06, z: z1 }
                    tbr = p.xyzToRender { x: orr, y: 0.06, z: z2 }
                    tbl = p.xyzToRender { x: ol,  y: 0.06, z: z2 }
                C.setFillStyle ctx "white"
                C.setStrokeStyle ctx "black"
                C.setLineWidth ctx 1.0
                C.beginPath ctx
                C.moveTo ctx tfl.x tfl.y
                C.lineTo ctx tfr.x tfr.y
                C.lineTo ctx tbr.x tbr.y
                C.lineTo ctx tbl.x tbl.y
                C.closePath ctx
                C.fill ctx
                C.stroke ctx
                C.setGlobalAlpha ctx 1.0
              HOPO -> do
                -- HOPO: smaller note with a light border and a white top
                let inset = (col.r - col.l) * 0.24
                    ol = col.l + inset
                    orr = col.r - inset
                    rec = { x1: ol, x2: orr, y1: 0.06, y2: 0.0, z1: z1, z2: z2 }
                C.setStrokeStyle ctx "rgb(200,200,200)"
                C.setLineWidth ctx 1.5
                perspCube ctx p rec
                -- white top surface
                let tfl = p.xyzToRender { x: ol,  y: 0.06, z: z1 }
                    tfr = p.xyzToRender { x: orr, y: 0.06, z: z1 }
                    tbr = p.xyzToRender { x: orr, y: 0.06, z: z2 }
                    tbl = p.xyzToRender { x: ol,  y: 0.06, z: z2 }
                C.setFillStyle ctx "white"
                C.setStrokeStyle ctx "black"
                C.setLineWidth ctx 1.0
                C.beginPath ctx
                C.moveTo ctx tfl.x tfl.y
                C.lineTo ctx tfr.x tfr.y
                C.lineTo ctx tbr.x tbr.y
                C.lineTo ctx tbl.x tbl.y
                C.closePath ctx
                C.fill ctx
                C.stroke ctx
  -- Fade the far (top) 30% of the highway into the background so notes/rails
  -- dissolve in rather than popping at the box edge. The fade colour matches the
  -- app background — 54,59,123 normally, black when that setting is on — opaque
  -- at the very top fading to transparent lower down.
  let bgFade = if stuff.app.settings.blackBackground then "16,16,22" else "54,59,123"
  fadeGrad <- C.createLinearGradient ctx { x0: rect.x, y0: rect.y, x1: rect.x, y1: rect.y + rect.height * 0.30 }
  C.addColorStop fadeGrad 0.0 ("rgba(" <> bgFade <> ",1.0)")
  C.addColorStop fadeGrad 1.0 ("rgba(" <> bgFade <> ",0.0)")
  C.setGradientFillStyle ctx fadeGrad
  C.fillRect ctx { x: rect.x, y: rect.y, width: rect.width, height: rect.height * 0.30 }
  C.restore ctx
  drawBadgeVertical badge targetX perspWidth stuff
  pure $ targetX + perspWidth + customize.marginWidth
