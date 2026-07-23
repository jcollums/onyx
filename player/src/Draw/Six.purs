module Draw.Six (drawSix, drawSixP) where

import           Prelude

import           Data.Array              (cons, range, snoc)
import           Data.Foldable           (for_, any)
import           Data.Int                (round, toNumber)
import           Data.List               as L
import           Data.Maybe              (Maybe (..))
import           Data.Time.Duration      (Seconds (..), negateDuration)
import           Data.Tuple              (Tuple (..))
import           Graphics.Canvas         as C

import           Draw.Common             (Draw, drawImage, fillRect, secToNum,
                                          setFillStyle, drawBeats, BadgeInfo, drawBadgeVertical)
import           Draw.Perspective        (perspBox, perspCube, perspLine, strikePadPath, perspBand, clipHighway, perspBandsFromMap)
import           Images
import           OnyxMap                 as Map
import           Song                    (GuitarNoteType (..), Six (..),
                                          Sustainable (..))
import           Style                   (customize)
import Data.Newtype (unwrap)

data SixColor
  = SixOpen
  | SixBlack
  | SixWhite
  | SixBoth

drawSix :: Six -> BadgeInfo -> Int -> Draw Int
drawSix (Six six) badge targetX stuff = do
  windowH <- map round $ C.getCanvasHeight stuff.canvas
  let pxToSecsVert px = stuff.pxToSecsVert (windowH - px) <> stuff.time
      secsToPxVert secs = windowH - stuff.secsToPxVert (secs <> negateDuration stuff.time)
      widthFret = customize.widthStandardFret
      widthHighway = 3 * widthFret + 2
      maxSecs = pxToSecsVert $ stuff.minY - 50
      minSecs = pxToSecsVert $ stuff.maxY + 50
      zoomDesc :: forall v m. (Monad m) => Map.Map Seconds v -> (Seconds -> v -> m Unit) -> m Unit
      zoomDesc = Map.zoomDescDo minSecs maxSecs
      zoomAsc :: forall v m. (Monad m) => Map.Map Seconds v -> (Seconds -> v -> m Unit) -> m Unit
      zoomAsc = Map.zoomAscDo minSecs maxSecs
      targetY = secsToPxVert stuff.time
      handedness n = if stuff.app.settings.leftyFlip then 2 - n else n
      drawH = stuff.maxY - stuff.minY
  -- Highway
  setFillStyle customize.highway stuff
  fillRect { x: toNumber targetX, y: toNumber stuff.minY, width: 110.0, height: toNumber drawH } stuff
  -- Solo highway
  setFillStyle customize.highwaySolo stuff
  let startsAsSolo = case Map.lookupLE minSecs six.solo of
        Nothing           -> false
        Just { value: v } -> v
      soloEdges
        = L.fromFoldable
        $ cons (Tuple minSecs startsAsSolo)
        $ flip snoc (Tuple maxSecs false)
        $ Map.doTupleArray (zoomAsc six.solo)
      drawSolos L.Nil            = pure unit
      drawSolos (L.Cons _ L.Nil) = pure unit
      drawSolos (L.Cons (Tuple s1 b1) rest@(L.Cons (Tuple s2 _) _)) = do
        let y1 = secsToPxVert s1
            y2 = secsToPxVert s2
        when b1 $ for_ (map (\i -> i * widthFret + 2) $ range 0 2) \offsetX -> do
          fillRect { x: toNumber $ targetX + offsetX, y: toNumber y2, width: toNumber $ widthFret - 2, height: toNumber $ y1 - y2 } stuff
        drawSolos rest
  drawSolos soloEdges
  -- Solo edges
  zoomDesc six.solo \secs _ -> do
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
  for_ (map (\i -> i * widthFret) $ range 0 3) \offsetX -> do
    fillRect { x: toNumber $ targetX + offsetX, y: toNumber stuff.minY, width: 1.0, height: toNumber drawH } stuff
  setFillStyle customize.highwayDivider stuff
  for_ (map (\i -> i * widthFret + 1) $ range 0 3) \offsetX -> do
    fillRect { x: toNumber $ targetX + offsetX, y: toNumber stuff.minY, width: 1.0, height: toNumber drawH } stuff
  -- TODO lanes, bre
  -- Target
  drawImage image_highway_ghl_target (toNumber targetX) (toNumber targetY - 5.0) stuff
  -- Sustains
  let colors =
        [ { c: _.open, x:            0 * widthFret + 1, color: SixOpen  }
        , { c: _.b1  , x: handedness 0 * widthFret + 1, color: SixBlack }
        , { c: _.b2  , x: handedness 1 * widthFret + 1, color: SixBlack }
        , { c: _.b3  , x: handedness 2 * widthFret + 1, color: SixBlack }
        , { c: _.w1  , x: handedness 0 * widthFret + 1, color: SixWhite }
        , { c: _.w2  , x: handedness 1 * widthFret + 1, color: SixWhite }
        , { c: _.w3  , x: handedness 2 * widthFret + 1, color: SixWhite }
        , { c: _.bw1 , x: handedness 0 * widthFret + 1, color: SixBoth  }
        , { c: _.bw2 , x: handedness 1 * widthFret + 1, color: SixBoth  }
        , { c: _.bw3 , x: handedness 2 * widthFret + 1, color: SixBoth  }
        ]
      getShades sc = case sc of
        SixWhite -> if stuff.app.settings.leftyFlip then customize.sustainBlackGHL else customize.sustainWhiteGHL
        SixBoth  -> customize.sustainBothGHL
        SixBlack -> if stuff.app.settings.leftyFlip then customize.sustainWhiteGHL else customize.sustainBlackGHL
        SixOpen  -> customize.sustainOpenGHL
      blackImages = { strum: image_gem_black, hopo: image_gem_black_hopo, tap: image_gem_black_tap, energy: image_gem_ghl_energy }
      whiteImages = { strum: image_gem_white, hopo: image_gem_white_hopo, tap: image_gem_white_tap, energy: image_gem_ghl_energy }
      getGemImages sc = case sc of
        SixBlack -> if stuff.app.settings.leftyFlip then whiteImages else blackImages
        SixWhite -> if stuff.app.settings.leftyFlip then blackImages else whiteImages
        SixBoth  -> if stuff.app.settings.leftyFlip
          then { strum: image_gem_whiteblack, hopo: image_gem_whiteblack_hopo, tap: image_gem_whiteblack_tap, energy: image_gem_ghl_energy }
          else { strum: image_gem_blackwhite, hopo: image_gem_blackwhite_hopo, tap: image_gem_blackwhite_tap, energy: image_gem_ghl_energy }
        SixOpen  -> { strum: image_gem_openghl, hopo: image_gem_openghl_hopo, tap: image_gem_openghl_tap, energy: image_gem_openghl_energy }
  for_ colors \{ c: getEvents, x: offsetX, color: thisColor } -> do
    let thisEvents = getEvents $ unwrap six.notes
        offsetX' = case thisColor of
          SixOpen -> 1 * widthFret + 1
          _       -> offsetX
        isEnergy secs = case Map.lookupLE secs six.energy of
          Nothing           -> false
          Just { value: v } -> v
        hitAtY = if stuff.app.settings.autoplay then targetY else stuff.maxY + 50
        drawSustainBlock ystart yend energy = when (ystart < hitAtY || yend < hitAtY) do
          let ystart' = min ystart hitAtY
              yend'   = min yend   hitAtY
              sustaining = stuff.app.settings.autoplay && (targetY < ystart || targetY < yend)
              shades = if energy
                then customize.sustainEnergy
                else getShades thisColor
              h = yend' - ystart' + 1
          setFillStyle customize.sustainBorder stuff
          fillRect { x: toNumber $ targetX + offsetX' + 14, y: toNumber ystart', width: 1.0, height: toNumber h } stuff
          fillRect { x: toNumber $ targetX + offsetX' + 22, y: toNumber ystart', width: 1.0, height: toNumber h } stuff
          setFillStyle shades.light stuff
          fillRect { x: toNumber $ targetX + offsetX' + 15, y: toNumber ystart', width: 1.0, height: toNumber h } stuff
          setFillStyle shades.normal stuff
          fillRect { x: toNumber $ targetX + offsetX' + 16, y: toNumber ystart', width: 5.0, height: toNumber h } stuff
          setFillStyle shades.dark stuff
          fillRect { x: toNumber $ targetX + offsetX' + 21, y: toNumber ystart', width: 1.0, height: toNumber h } stuff
          when sustaining do
            setFillStyle shades.light stuff
            fillRect { x: toNumber $ targetX + offsetX' + 1, y: toNumber $ targetY - 4, width: toNumber $ widthFret - 1, height: 8.0 } stuff

        go Nothing L.Nil = pure unit
        go sust (L.Cons (Tuple secs v) rest) = do
          case sust of
            Nothing -> pure unit
            Just secsStart -> drawSustainBlock (secsToPxVert secs) (secsToPxVert secsStart) $ isEnergy secsStart
          let newSustain = case v of
                Sustain _ -> Just secs
                _         -> Nothing
          go newSustain rest
        go (Just secsStart) L.Nil = do
          drawSustainBlock stuff.minY (secsToPxVert secsStart) $ isEnergy secsStart

        startSustain = case Map.lookupLT (pxToSecsVert stuff.maxY) thisEvents of
          Just { key: secsStart, value: Sustain _ } -> Just secsStart
          _                                         -> Nothing

    go startSustain $ L.fromFoldable $ Map.doTupleArray (zoomAsc thisEvents)
  -- Sustain ends
  for_ colors \{ c: getEvents, x: offsetX, color: thisColor } -> do
    setFillStyle customize.sustainBorder stuff
    zoomDesc (getEvents $ unwrap six.notes) \secs evt -> case evt of
      SustainEnd -> do
        let futureSecs = secToNum $ secs <> negateDuration stuff.time
            trailX = case thisColor of
              SixOpen -> 1 * widthFret + 1
              _       -> offsetX
        if stuff.app.settings.autoplay && futureSecs <= 0.0
          then pure unit -- note is in the past or being hit now
          else fillRect
            { x: toNumber $ targetX + trailX + 14
            , y: toNumber $ secsToPxVert secs
            , width: 9.0
            , height: 1.0
            } stuff
      _ -> pure unit
  -- Notes
  for_ colors \{ c: getEvents, x: offsetX, color: thisColor } -> do
    let {strum: strumImage, hopo: hopoImage, tap: tapImage, energy: energyOverlay} = getGemImages thisColor
    zoomDesc (getEvents $ unwrap six.notes) \secs evt -> let
      withNoteType sht = do
        let futureSecs = secToNum $ secs <> negateDuration stuff.time
            trailX = case thisColor of
              SixOpen -> 1 * widthFret + 1
              _       -> offsetX
        if stuff.app.settings.autoplay && futureSecs <= 0.0
          then do
            -- note is in the past or being hit now
            if (-0.1) < futureSecs
              then do
                setFillStyle ((getShades thisColor).hit $ (futureSecs + 0.1) / 0.05) stuff
                fillRect { x: toNumber $ targetX + trailX + 1, y: toNumber $ targetY - 4, width: toNumber $ widthFret - 1, height: 8.0 } stuff
              else pure unit
          else do
            let y = secsToPxVert secs
                isEnergy = case Map.lookupLE secs six.energy of
                  Just {value: bool} -> bool
                  Nothing            -> false
                img = case sht of
                  Strum -> strumImage
                  HOPO  -> hopoImage
                  Tap   -> tapImage
                x' = targetX + offsetX
                y' = case thisColor of
                  SixOpen -> y - 3
                  _       -> y - 5
            drawImage img (toNumber x') (toNumber y') stuff
            when isEnergy $ drawImage energyOverlay (toNumber x') (toNumber y') stuff
      in case evt of
        Note    sht -> withNoteType sht
        Sustain sht -> withNoteType sht
        SustainEnd  -> pure unit
  -- Draw badge below target
  drawBadgeVertical badge targetX widthHighway stuff
  -- Return targetX of next track
  pure $ targetX + widthHighway + customize.marginWidth

-- | 3D perspective version of the GHL (6-fret) highway: 3 lanes with
-- | black / white / both gems, plus open notes.
drawSixP :: Six -> BadgeInfo -> Int -> Draw Int
drawSixP (Six six) badge targetX stuff = do
  let ctx = stuff.context
      perspWidth = stuff.track3DWidth
      p = perspBox targetX perspWidth stuff.track3DTop stuff.maxY 0.78 stuff.time
      rect = p.rect
      bottomY = rect.y + rect.height
      autoplay = stuff.app.settings.autoplay
      handed i = if stuff.app.settings.leftyFlip then 2 - i else i
      laneBounds i = let h = handed i in { l: toNumber h / 3.0 + 0.045, r: toNumber (h + 1) / 3.0 - 0.045 }
      openBounds = { l: 0.05, r: 0.95 }
      energyFill = "#6cf7c6"
      energyLit  = "#a5fae0" -- lightened cyan for a held energy (overdrive) tail
      isEnergyAt secs = case Map.lookupLE secs six.energy of
        Just { value: b } -> b
        Nothing           -> false
      -- GHL has 3 physical lanes, each holding a black gem, a white gem, or a
      -- "both" gem; so the 9 fret lanes (b1-3/w1-3/bw1-3) collapse onto lanes
      -- 0/1/2 distinguished by colour (`sc`), plus the full-width open (lane -1).
      colors =
        [ { get: _.open, lane: -1, sc: SixOpen  }
        , { get: _.b1,   lane: 0,  sc: SixBlack }
        , { get: _.b2,   lane: 1,  sc: SixBlack }
        , { get: _.b3,   lane: 2,  sc: SixBlack }
        , { get: _.w1,   lane: 0,  sc: SixWhite }
        , { get: _.w2,   lane: 1,  sc: SixWhite }
        , { get: _.w3,   lane: 2,  sc: SixWhite }
        , { get: _.bw1,  lane: 0,  sc: SixBoth  }
        , { get: _.bw2,  lane: 1,  sc: SixBoth  }
        , { get: _.bw3,  lane: 2,  sc: SixBoth  }
        ]
      boundsOf col = if col.lane < 0 then openBounds else laneBounds col.lane
      gemFill sc = case sc of
        SixOpen  -> "#b14fd6"
        SixWhite -> "#e6e6e6"
        _        -> "#2d2d2d" -- black / both body
      -- "lit" gem colour while a sustain is being held: brighten the dark/purple
      -- gems; the white gem is already bright, so darken it a bit so the change
      -- still reads.
      litFill sc = case sc of
        SixOpen  -> "#d98cf0" -- brighter purple
        SixWhite -> "#c0c0c0" -- darkened white (kept clear of the lit black tone)
        _        -> "#5a5a5a" -- gently brightened black / both body
      gemEdge sc = case sc of
        SixWhite -> "black"
        SixOpen  -> "black"
        _        -> "rgb(205,205,205)" -- light edge so dark gems read on the dark highway
      whiteTop sc = case sc of
        SixBoth -> true
        _       -> false
      drawTopFace xl xr yTop z1 z2 col = do
        let tfl = p.xyzToRender { x: xl, y: yTop, z: z1 }
            tfr = p.xyzToRender { x: xr, y: yTop, z: z1 }
            tbr = p.xyzToRender { x: xr, y: yTop, z: z2 }
            tbl = p.xyzToRender { x: xl, y: yTop, z: z2 }
        C.setFillStyle ctx col
        C.beginPath ctx
        C.moveTo ctx tfl.x tfl.y
        C.lineTo ctx tfr.x tfr.y
        C.lineTo ctx tbr.x tbr.y
        C.lineTo ctx tbl.x tbl.y
        C.closePath ctx
        C.fill ctx
      drawTail col s1 s2 = do
        let b = boundsOf col
            cx = (b.l + b.r) / 2.0
            hw = (b.r - b.l) * 0.30
            s1' = if autoplay then max s1 stuff.time else s1
            -- held = this sustain is currently crossing the strike line (being
            -- auto-hit): light its tail up and keep its fret pad lit
            held = autoplay && s1 <= stuff.time && stuff.time < s2
        when (s1' < s2) do
          -- keep the fret pad lit while held (open notes use the purple
          -- strike-zone flash, kept lit via openHitting instead)
          when (held && col.lane >= 0) do
            C.setFillStyle ctx "rgba(255,255,255,0.55)"
            strikePadPath ctx p b.l b.r
            C.fill ctx
          C.setStrokeStyle ctx "black"
          C.setLineWidth ctx 1.5
          C.setFillStyle ctx (if isEnergyAt s1 then (if held then energyLit else energyFill) else if held then litFill col.sc else gemFill col.sc)
          perspCube ctx p { x1: cx - hw, x2: cx + hw, y1: 0.05, y2: 0.0, z1: s1', z2: s2 }
      drawHead col secs sht = do
        let b = boundsOf col
            futureSecs = secToNum $ secs <> negateDuration stuff.time
            fill = if isEnergyAt secs then energyFill else gemFill col.sc
        if autoplay && futureSecs <= 0.0
          then when ((-0.1) < futureSecs && col.lane >= 0) do
            -- light the struck fret's pad white (open notes are handled by the
            -- purple strike-zone flash drawn under the pads)
            C.setFillStyle ctx "rgba(255,255,255,0.55)"
            strikePadPath ctx p b.l b.r
            C.fill ctx
          else do
            let z1 = secs <> Seconds (-0.012)
                z2 = secs <> Seconds 0.012
            C.setStrokeStyle ctx (gemEdge col.sc)
            C.setFillStyle ctx fill
            case sht of
              Strum -> do
                C.setLineWidth ctx 1.5
                perspCube ctx p { x1: b.l, x2: b.r, y1: 0.09, y2: 0.0, z1: z1, z2: z2 }
                when (whiteTop col.sc) (drawTopFace b.l b.r 0.09 z1 z2 "white")
              Tap -> do
                -- tap: a smaller note (like a HOPO) but semi-transparent
                let inset = (b.r - b.l) * 0.24
                C.setGlobalAlpha ctx 0.5
                C.setLineWidth ctx 1.5
                perspCube ctx p { x1: b.l + inset, x2: b.r - inset, y1: 0.06, y2: 0.0, z1: z1, z2: z2 }
                when (whiteTop col.sc) (drawTopFace (b.l + inset) (b.r - inset) 0.06 z1 z2 "white")
                C.setGlobalAlpha ctx 1.0
              HOPO -> do
                let inset = (b.r - b.l) * 0.24
                C.setLineWidth ctx 1.5
                perspCube ctx p { x1: b.l + inset, x2: b.r - inset, y1: 0.06, y2: 0.0, z1: z1, z2: z2 }
                when (whiteTop col.sc) (drawTopFace (b.l + inset) (b.r - inset) 0.06 z1 z2 "white")
  C.save ctx
  clipHighway ctx p
  -- highway floor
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
  for_ [1, 2] \i -> perspLine ctx p
    { x: toNumber i / 3.0, y: 0.0, z: p.minSecs }
    { x: toNumber i / 3.0, y: 0.0, z: p.maxSecs }
  -- rails
  C.setStrokeStyle ctx "rgb(150,151,170)"
  C.setLineWidth ctx 2.0
  for_ [0.0, 1.0] \x -> perspLine ctx p
    { x: x, y: 0.0, z: p.minSecs }
    { x: x, y: 0.0, z: p.maxSecs }
  -- solo highlight
  perspBandsFromMap ctx p six.solo "rgba(91,137,185,0.3)"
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
      -- is the open note being auto-hit right now? true for a head within the
      -- last 0.1s, and stays true while an open sustain is being held
      openMap = _.open $ unwrap six.notes
      openHitting = autoplay &&
        ( any (\(Tuple _ v) -> case v of
                SustainEnd -> false
                _          -> true)
              (Map.doTupleArray (Map.zoomAscDo (stuff.time <> Seconds (-0.1)) stuff.time openMap))
          || case Map.lookupLE stuff.time openMap of
               Just { value: Sustain _ } -> true
               _                         -> false
        )
  -- open auto-hit: light the whole strike zone purple (the open note's colour),
  -- drawn UNDER the pads so the area the strike line occupies flashes but the
  -- fret pads stay on top
  when openHitting $ perspBand ctx p zNear zFar "rgba(177,79,214,0.7)"
  -- fret targets: 3 neutral pads (GHL frets are not colour-coded)
  C.setStrokeStyle ctx "black"
  C.setLineWidth ctx 1.0
  for_ [0, 1, 2] \i -> do
    let b = laneBounds i
    C.setFillStyle ctx "rgb(120,120,135)"
    strikePadPath ctx p b.l b.r
    C.fill ctx
    C.stroke ctx
  -- purple highlight lines bracketing the strike zone (far/top + near/bottom edge)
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
  -- sustain tails
  for_ colors \col -> do
    let evMap = col.get $ unwrap six.notes
        evs = L.fromFoldable $ Map.doTupleArray (Map.zoomAscDo p.minSecs p.maxSecs evMap)
        goSus mst lst = case lst of
          L.Nil -> case mst of
            Just s1 -> drawTail col s1 p.maxSecs
            Nothing -> pure unit
          L.Cons (Tuple secs v) rest -> do
            case mst of
              Just s1 -> drawTail col s1 secs
              Nothing -> pure unit
            goSus (case v of
              Sustain _ -> Just secs
              _         -> Nothing) rest
        startSus = case Map.lookupLT p.minSecs evMap of
          Just { key: s, value: Sustain _ } -> Just s
          _                                 -> Nothing
    goSus startSus evs
  -- note heads (far to near)
  for_ colors \col -> do
    Map.zoomDescDo p.minSecs p.maxSecs (col.get $ unwrap six.notes) \secs v -> case v of
      Note sht    -> drawHead col secs sht
      Sustain sht -> drawHead col secs sht
      SustainEnd  -> pure unit
  -- top fade (matches the app background — black when that setting is on, else 54,59,123)
  let bgFade = if stuff.app.settings.blackBackground then "16,16,22" else "54,59,123"
  fadeGrad <- C.createLinearGradient ctx { x0: rect.x, y0: rect.y, x1: rect.x, y1: rect.y + rect.height * 0.30 }
  C.addColorStop fadeGrad 0.0 ("rgba(" <> bgFade <> ",1.0)")
  C.addColorStop fadeGrad 1.0 ("rgba(" <> bgFade <> ",0.0)")
  C.setGradientFillStyle ctx fadeGrad
  C.fillRect ctx { x: rect.x, y: rect.y, width: rect.width, height: rect.height * 0.30 }
  C.restore ctx
  drawBadgeVertical badge targetX perspWidth stuff
  pure $ targetX + perspWidth + customize.marginWidth
