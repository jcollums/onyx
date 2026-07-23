module Draw.ProKeys (drawProKeysFast, drawProKeysP) where

import           Prelude

import           Data.Array              (length, take, zip, (..), filter, head, last, index)
import           Data.Foldable           (elem, for_, sum)
import           Data.Int                (round, toNumber)
import           Data.Int.Bits           (shr)
import           Data.List               as L
import           Data.Maybe              (Maybe (..), isJust, isNothing, maybe, fromMaybe)
import           Data.Time.Duration      (Seconds (..), negateDuration)
import           Data.Tuple              (Tuple (..))
import           Graphics.Canvas         as C

import           Draw.Common             (Draw, drawImage, drawLaneCap, drawLaneBody, fillRect,
                                          onContext, secToNum, setFillStyle,
                                          strokeRect, BadgeInfo, drawBadgeVertical)
import           Draw.Perspective        (perspBox, perspCube, perspLine, clipHighway, perspBand, perspColBand)
import           Images
import           OnyxMap                 as Map
import           Song
import           Style                   (customize)

data PKHighway
  = RailingLight
  | RailingDark
  | WhiteKey
  | WhiteKeyShort
  | BlackKey

pkHighway :: L.List PKHighway
pkHighway = L.fromFoldable
  [ RailingLight, RailingDark, WhiteKey, BlackKey, WhiteKey, BlackKey, WhiteKeyShort
  , RailingLight, RailingDark, WhiteKey, BlackKey, WhiteKey, BlackKey, WhiteKey, BlackKey, WhiteKeyShort
  , RailingLight, RailingDark, WhiteKey, BlackKey, WhiteKey, BlackKey, WhiteKeyShort
  , RailingLight, RailingDark, WhiteKey, BlackKey, WhiteKey, BlackKey, WhiteKey, BlackKey, WhiteKeyShort
  , RailingLight, RailingDark, WhiteKeyShort
  , RailingLight, RailingDark
  ]

inits :: forall a. Array a -> Array (Array a)
inits ary = map (\n -> take n ary) (0 .. length ary)

pitchList :: Array { pitch :: Pitch, offsetX :: Int, isBlack :: Boolean }
pitchList = do
  let allPitches = [RedC,RedCs,RedD,RedDs,RedE,YellowF,YellowFs,YellowG,YellowGs,YellowA,YellowAs,YellowB,BlueC,BlueCs,BlueD,BlueDs,BlueE,GreenF,GreenFs,GreenG,GreenGs,GreenA,GreenAs,GreenB,OrangeC]
      isBlack p = elem p [RedCs,RedDs,YellowFs,YellowGs,YellowAs,BlueCs,BlueDs,GreenFs,GreenGs,GreenAs]
  Tuple pitch lowerPitches <- zip allPitches $ inits allPitches
  pure
    { pitch: pitch
    , offsetX: 1 + sum (map (\p -> if isBlack p then 10 else 12) lowerPitches)
    , isBlack: isBlack pitch
    }

drawProKeysFast :: ProKeysFast -> BadgeInfo -> Int -> Draw Int
drawProKeysFast pkf badge targetX stuff = do
  windowH <- map round $ C.getCanvasHeight stuff.canvas
  let pxToSecsVert px = stuff.pxToSecsVert (windowH - px) <> stuff.time
      secsToPxVert secs = windowH - stuff.secsToPxVert (secs <> negateDuration stuff.time)
      maxSecs = pxToSecsVert $ stuff.minY - 50
      minSecs = pxToSecsVert $ stuff.maxY + 50
      zoomAsc  = addMax $ addMin $ L.fromFoldable $ Map.doTupleArray (Map.zoomAscDo minSecs maxSecs pkf)
      zoomDesc = L.reverse zoomAsc

      addMin L.Nil = let
        s = case Map.lookupLE minSecs pkf of
          Nothing -> emptyProKeysState
          Just o -> extendPK _.future o.value
        in L.Cons (Tuple minSecs s) L.Nil
      addMin xs@(L.Cons (Tuple _ pks) _) = L.Cons (Tuple minSecs (extendPK _.past pks)) xs

      addMax (L.Cons t@(Tuple _ pks) L.Nil) = L.Cons t $ L.Cons (Tuple maxSecs (extendPK _.future pks)) L.Nil
      addMax (L.Cons t rest) = L.Cons t $ addMax rest
      addMax L.Nil = let
        s = case Map.lookupGE maxSecs pkf of
          Nothing -> emptyProKeysState
          Just o -> extendPK _.past o.value
        in L.Cons (Tuple maxSecs s) L.Nil

      targetY = secsToPxVert stuff.time
      drawH = stuff.maxY - stuff.minY
      widthHighway = 282
  -- Highway
  let drawHighway _    L.Nil                 = pure unit
      drawHighway xpos (L.Cons chunk chunks) = do
        let params = case chunk of
              RailingLight  -> { color: customize.highwayRailing , width: 1  }
              RailingDark   -> { color: customize.highwayDivider , width: 1  }
              WhiteKey      -> { color: customize.highway        , width: 11 }
              WhiteKeyShort -> { color: customize.highway        , width: 10 }
              BlackKey      -> { color: customize.highwayBlackKey, width: 11 }
        setFillStyle params.color stuff
        fillRect { x: toNumber xpos, y: toNumber stuff.minY, width: toNumber params.width, height: toNumber drawH } stuff
        drawHighway (xpos + params.width) chunks
  drawHighway targetX pkHighway
  -- Solo highway
  let drawSoloHighway _    _  _  L.Nil                 = pure unit
      drawSoloHighway xpos y1 y2 (L.Cons chunk chunks) = do
        let params = case chunk of
              RailingLight  -> { color: Nothing                           , width: 1  }
              RailingDark   -> { color: Nothing                           , width: 1  }
              WhiteKey      -> { color: Just customize.highwaySolo        , width: 11 }
              WhiteKeyShort -> { color: Just customize.highwaySolo        , width: 10 }
              BlackKey      -> { color: Just customize.highwaySoloBlackKey, width: 11 }
        case params.color of
          Nothing -> pure unit
          Just c  -> do
            setFillStyle c stuff
            fillRect { x: toNumber xpos, y: toNumber y1, width: toNumber params.width, height: toNumber $ y2 - y1 } stuff
        drawSoloHighway (xpos + params.width) y1 y2 chunks
      drawSolos (L.Cons (Tuple s1 (ProKeysState pks1)) rest@(L.Cons (Tuple s2 _) _)) = do
        when pks1.solo.future $ drawSoloHighway targetX (secsToPxVert s1) (secsToPxVert s2) pkHighway
        drawSolos rest
      drawSolos _ = pure unit
  drawSolos zoomAsc
  -- Solo edges
  for_ zoomAsc \(Tuple secs (ProKeysState pks)) -> when pks.solo.now do
    let y = secsToPxVert secs
    setFillStyle customize.highwaySoloEdge stuff
    fillRect { x: toNumber targetX, y: toNumber y, width: toNumber widthHighway, height: 1.0 } stuff
  -- Beats
  -- TODO zoom into the beats map only once for all highways
  Map.zoomDescDo minSecs maxSecs (case stuff.song of Song o -> case o.beats of Beats o' -> o'.lines) \secs evt -> do
    let y = secsToPxVert secs
        h = case evt of
          Bar      -> customize.highwayBarHeight
          Beat     -> customize.highwayBeatHeight
          HalfBeat -> customize.highwayHalfBeatHeight
    setFillStyle customize.highwayLine stuff
    fillRect { x: toNumber targetX + 1.0, y: toNumber $ y - shr h 1, width: toNumber widthHighway - 1.0, height: toNumber h } stuff
  -- Lanes
  for_ pitchList \{pitch: pitch, offsetX: offsetX, isBlack: isBlack} -> let
    goCap xs@(L.Cons (Tuple s1 (ProKeysState pks1)) _) = do
      let this f = maybe false f $ Map.lookup pitch pks1.lanes
          past   = this _.past   || pks1.bre.past
          future = this _.future || pks1.bre.future
      when (past /= future) $ drawLaneCap
        { x: targetX + offsetX + if isBlack then 0 else 1
        , y: secsToPxVert s1
        , width: 11
        } stuff
      goBody xs
    goCap L.Nil = pure unit
    goBody (L.Cons (Tuple s1 (ProKeysState pks1)) rest@(L.Cons (Tuple s2 _) _)) = do
      when (maybe false _.future (Map.lookup pitch pks1.lanes) || pks1.bre.future) let
        y1 = secsToPxVert s1
        y2 = secsToPxVert s2
        in drawLaneBody
          { x: targetX + offsetX + if isBlack then 0 else 1
          , y: y2
          , width: 11
          , height: y1 - y2
          } stuff
      goCap rest
    goBody xs = goCap $ L.drop 1 xs
    in goCap zoomAsc
  -- Target
  drawImage image_highway_prokeys_target (toNumber targetX) (toNumber targetY - 5.0) stuff
  -- Ranges
  setFillStyle customize.proKeysRangeOverlay stuff
  let drawRange s1 s2 rng = let
        y = toNumber (secsToPxVert s1)
        h = toNumber (secsToPxVert s2) - y
        rects = case rng of
          RangeC -> [{x: toNumber $ targetX + 192, y: y, width: 90.0, height: h}]
          RangeD -> [{x: toNumber $ targetX + 2, y: y, width: 22.0, height: h}, {x: toNumber $ targetX + 203, y: y, width: 79.0, height: h}]
          RangeE -> [{x: toNumber $ targetX + 2, y: y, width: 44.0, height: h}, {x: toNumber $ targetX + 225, y: y, width: 57.0, height: h}]
          RangeF -> [{x: toNumber $ targetX + 2, y: y, width: 56.0, height: h}, {x: toNumber $ targetX + 247, y: y, width: 35.0, height: h}]
          RangeG -> [{x: toNumber $ targetX + 2, y: y, width: 78.0, height: h}, {x: toNumber $ targetX + 270, y: y, width: 12.0, height: h}]
          RangeA -> [{x: toNumber $ targetX + 2, y: y, width: 100.0, height: h}]
        in for_ rects \rect -> fillRect rect stuff
      drawRanges (L.Cons (Tuple s1 (ProKeysState pks1)) rest@(L.Cons (Tuple s2 _) _)) = do
        case pks1.ranges.future of
          Nothing -> pure unit
          Just rng -> drawRange s1 s2 rng
        drawRanges rest
      drawRanges _ = pure unit
  drawRanges zoomAsc
  -- Sustains
  for_ pitchList \{ pitch: pitch, offsetX: offsetX, isBlack: isBlack } -> do
    let hitAtY = if stuff.app.settings.autoplay then targetY else stuff.maxY + 50
        drawSustainBlock ystart yend energy = when (ystart < hitAtY || yend < hitAtY) do
          let ystart' = min ystart hitAtY
              yend'   = min yend   hitAtY
              sustaining = stuff.app.settings.autoplay && (targetY < ystart || targetY < yend)
              shades = if energy
                then if isBlack
                  then customize.sustainBlackKeyEnergy
                  else customize.sustainEnergy
                else if isBlack
                  then customize.sustainBlackKey
                  else customize.sustainWhiteKey
              h = yend' - ystart' + 1
              offsetX' = offsetX + if isBlack then 0 else 1
          setFillStyle customize.sustainBorder stuff
          fillRect { x: toNumber $ targetX + offsetX' + 2, y: toNumber ystart', width: 1.0, height: toNumber h } stuff
          fillRect { x: toNumber $ targetX + offsetX' + 8, y: toNumber ystart', width: 1.0, height: toNumber h } stuff
          setFillStyle shades.light stuff
          fillRect { x: toNumber $ targetX + offsetX' + 3, y: toNumber ystart', width: 1.0, height: toNumber h } stuff
          setFillStyle shades.normal stuff
          fillRect { x: toNumber $ targetX + offsetX' + 4, y: toNumber ystart', width: 3.0, height: toNumber h } stuff
          setFillStyle shades.dark stuff
          fillRect { x: toNumber $ targetX + offsetX' + 7, y: toNumber ystart', width: 1.0, height: toNumber h } stuff
          when sustaining do
            setFillStyle shades.light stuff
            fillRect { x: toNumber $ targetX + offsetX + 1, y: toNumber $ targetY - 4, width: if isBlack then 9.0 else 11.0, height: 8.0 } stuff
        drawSustains (L.Cons (Tuple s1 (ProKeysState pks1)) rest@(L.Cons (Tuple s2 _) _)) = do
          case Map.lookup pitch pks1.notes >>= _.future of
            Nothing -> pure unit
            Just energy -> drawSustainBlock (secsToPxVert s2) (secsToPxVert s1) energy
          drawSustains rest
        drawSustains _ = pure unit
    drawSustains zoomAsc
  -- Sustain ends
  for_ pitchList \{ pitch: pitch, offsetX: offsetX, isBlack: isBlack } -> do
    setFillStyle customize.sustainBorder stuff
    for_ zoomDesc \(Tuple secs (ProKeysState pks)) -> case Map.lookup pitch pks.notes of
      Nothing -> pure unit
      Just o -> when (isJust o.past && isNothing o.future) do
        let futureSecs = secToNum $ secs <> negateDuration stuff.time
        if stuff.app.settings.autoplay && futureSecs <= 0.0
          then pure unit -- note is in the past or being hit now
          else fillRect
            { x: toNumber $ targetX + offsetX + if isBlack then 2 else 3
            , y: toNumber $ secsToPxVert secs
            , width: 7.0
            , height: 1.0
            } stuff
  -- Notes
  for_ pitchList \{ pitch: pitch, offsetX: offsetX, isBlack: isBlack } -> do
    for_ zoomDesc \(Tuple secs (ProKeysState pks)) -> case Map.lookup pitch pks.notes >>= _.now of
      Nothing -> pure unit
      Just _  -> do
        let futureSecs = secToNum $ secs <> negateDuration stuff.time
            isGlissando = pks.gliss.future
        if stuff.app.settings.autoplay && futureSecs <= 0.0
          then do
            -- note is in the past or being hit now
            if (-0.1) < futureSecs
              then do
                let colors = if isBlack then customize.sustainBlackKey else customize.sustainWhiteKey
                setFillStyle (colors.hit $ (futureSecs + 0.1) / 0.05) stuff
                fillRect { x: toNumber $ targetX + offsetX + 1, y: toNumber $ targetY - 4, width: if isBlack then 9.0 else 11.0, height: 8.0 } stuff
              else pure unit
          else do
            let y = secsToPxVert secs
                isEnergy = pks.energy.future
                img = if isEnergy
                  then if isBlack then image_gem_blackkey_energy else image_gem_whitekey_energy
                  else if isBlack then image_gem_blackkey        else image_gem_whitekey
            drawImage img (toNumber $ targetX + offsetX) (toNumber $ y - 5) stuff
            when isGlissando do
              onContext (\ctx -> C.setStrokeStyle ctx customize.glissandoBorder) stuff
              onContext (\ctx -> C.setLineWidth ctx 1.0) stuff
              strokeRect { x: toNumber (targetX + offsetX) + 0.5, y: toNumber y - 4.5, width: 12.0, height: 9.0 } stuff
  -- Draw badge below target
  drawBadgeVertical badge targetX widthHighway stuff
  -- Return targetX of next track
  pure $ targetX + widthHighway + customize.marginWidth

-- | 3D perspective Pro Keys: a 25-key chromatic keyboard highway. White-key
-- | columns are drawn lighter; notes are white/black gems at the key positions.
drawProKeysP :: ProKeysFast -> BadgeInfo -> Int -> Draw Int
drawProKeysP pkf badge targetX stuff = do
  let ctx = stuff.context
      perspWidth = stuff.track3DWidth
      p = perspBox targetX perspWidth stuff.track3DTop stuff.maxY 0.78 stuff.time
      rect = p.rect
      bottomY = rect.y + rect.height
      autoplay = stuff.app.settings.autoplay
      energyFill = "#6cf7c6"
      energyLit  = "#a5fae0" -- lightened cyan for a held energy (overdrive) tail
      -- The keyboard is addressed in "keyboard px" — the same 1..282 horizontal
      -- coordinate the 2D Pro Keys highway uses (see drawProKeysFast). The 25 keys
      -- fall into 5 colour groups (one per octave-ish span); [lo,hi) are each
      -- group's px bounds and rgb is its base colour (red/yellow/blue/green/orange,
      -- matching the fret palette). These px values are mapped to 0..1 via `nx`.
      keyGroups =
        [ { lo: 1,   hi: 57,  rgb: "229,80,80" }
        , { lo: 57,  hi: 135, rgb: "225,234,44" }
        , { lo: 135, hi: 191, rgb: "44,142,234" }
        , { lo: 191, hi: 269, rgb: "81,232,78" }
        , { lo: 269, hi: 281, rgb: "232,173,25" }
        ]
      -- Pro Keys shows only the active ~17-key range window, zoomed to fill the
      -- highway width. The active window per range (in 2D keyboard px) comes from
      -- the range overlay. (Snaps on change for now; smooth shift is a follow-up.)
      rangeWindow r = case r of
        RangeC -> { lo: 0.0,   hi: 192.0 }
        RangeD -> { lo: 24.0,  hi: 203.0 }
        RangeE -> { lo: 46.0,  hi: 225.0 }
        RangeF -> { lo: 58.0,  hi: 247.0 }
        RangeG -> { lo: 80.0,  hi: 270.0 }
        RangeA -> { lo: 102.0, hi: 282.0 }
      windowOf mr = case mr of
        Just r  -> rangeWindow r
        Nothing -> { lo: 0.0, hi: 282.0 }
      shiftDur = 0.5 -- seconds to pan to a new range
      nowS = stuff.time
      -- range-change events near now (each carries prev + new range)
      nearbyStates = Map.doTupleArray (Map.zoomAscDo (nowS <> Seconds (-2.5)) (nowS <> Seconds 8.0) pkf)
      rangeChanges = do
        Tuple t (ProKeysState pks) <- nearbyStates
        if pks.ranges.past /= pks.ranges.future
          then [ { t: t, prev: pks.ranges.past, cur: pks.ranges.future } ]
          else []
      curRangeNow = case Map.lookupLE nowS pkf of
        Just { value: ProKeysState pks } -> pks.ranges.future
        Nothing -> Nothing
      recentShift = last (filter (\c -> c.t <= nowS) rangeChanges)
      -- `win` is the keyboard-px span currently filling the highway width. During
      -- the shiftDur after a range change we lerp (factor f: 0→1) from the old
      -- window to the new one so the view pans smoothly instead of snapping.
      win = case recentShift of
        Just c | secToNum (nowS <> negateDuration c.t) < shiftDur ->
          let f = secToNum (nowS <> negateDuration c.t) / shiftDur
              a = windowOf c.prev
              b = windowOf c.cur
          in { lo: a.lo + (b.lo - a.lo) * f, hi: a.hi + (b.hi - a.hi) * f }
        _ -> windowOf curRangeNow
      -- map a keyboard-px coordinate into the highway's normalized 0 (left rail)
      -- .. 1 (right rail), relative to the currently visible window
      nx px = (toNumber px - win.lo) / (win.hi - win.lo)
      -- measure-based shift warning: bar (downbeat) times near now
      songBeatLines = case stuff.song of Song o -> case o.beats of Beats o' -> o'.lines
      barTimes = do
        Tuple t bt <- Map.doTupleArray (Map.zoomAscDo (nowS <> Seconds (-1.0)) (nowS <> Seconds 10.0) songBeatLines)
        case bt of
          Bar -> [t]
          _   -> []
      nextShift = head (filter (\c -> c.t > nowS) rangeChanges)
      shiftWarning = case recentShift of
        -- keep the arrows up while the view is still panning
        Just c | secToNum (nowS <> negateDuration c.t) < shiftDur ->
          Just { right: (windowOf c.cur).lo > (windowOf c.prev).lo }
        _ -> case nextShift of
          Nothing -> Nothing
          Just c -> let
            before = filter (\bt -> bt <= c.t) barTimes
            n = length before
            wStart = if n >= 2 then fromMaybe nowS (index before (n - 2)) else nowS
            in if nowS >= wStart then Just { right: (windowOf c.cur).lo > win.lo } else Nothing
      laneOf o = if o.isBlack
        then { l: nx (o.offsetX + 1), r: nx (o.offsetX + 9) }
        else { l: nx (o.offsetX + 1), r: nx (o.offsetX + 11) }
      zoomAsc = addMax $ addMin $ L.fromFoldable $ Map.doTupleArray (Map.zoomAscDo p.minSecs p.maxSecs pkf)
      zoomDesc = L.reverse zoomAsc
      addMin L.Nil = let
        s = case Map.lookupLE p.minSecs pkf of
          Nothing -> emptyProKeysState
          Just o  -> extendPK _.future o.value
        in L.Cons (Tuple p.minSecs s) L.Nil
      addMin xs@(L.Cons (Tuple _ pks) _) = L.Cons (Tuple p.minSecs (extendPK _.past pks)) xs
      addMax (L.Cons t@(Tuple _ pks) L.Nil) = L.Cons t $ L.Cons (Tuple p.maxSecs (extendPK _.future pks)) L.Nil
      addMax (L.Cons t rest) = L.Cons t $ addMax rest
      addMax L.Nil = L.Nil
      drawStrip xl xr colr = do
        let a = p.xyzToRender { x: xl, y: 0.0, z: p.maxSecs }
            b = p.xyzToRender { x: xr, y: 0.0, z: p.maxSecs }
            c = p.xyzToRender { x: xr, y: 0.0, z: p.minSecs }
            d = p.xyzToRender { x: xl, y: 0.0, z: p.minSecs }
        C.setFillStyle ctx colr
        C.beginPath ctx
        C.moveTo ctx a.x a.y
        C.lineTo ctx b.x b.y
        C.lineTo ctx c.x c.y
        C.lineTo ctx d.x d.y
        C.closePath ctx
        C.fill ctx
      -- like drawStrip but only from the strike line up to the far end
      litStrip xl xr colr = do
        let a = p.xyzToRender { x: xl, y: 0.0, z: p.maxSecs }
            b = p.xyzToRender { x: xr, y: 0.0, z: p.maxSecs }
            c = p.xyzToRender { x: xr, y: 0.0, z: stuff.time }
            d = p.xyzToRender { x: xl, y: 0.0, z: stuff.time }
        C.setFillStyle ctx colr
        C.beginPath ctx
        C.moveTo ctx a.x a.y
        C.lineTo ctx b.x b.y
        C.lineTo ctx c.x c.y
        C.lineTo ctx d.x d.y
        C.closePath ctx
        C.fill ctx
  C.save ctx
  clipHighway ctx p
  -- floor (dark = black-key colour)
  let topR = p.railingsX rect.y
      botR = p.railingsX bottomY
  C.setFillStyle ctx "rgb(28,28,40)"
  C.beginPath ctx
  C.moveTo ctx botR.left bottomY
  C.lineTo ctx topR.left rect.y
  C.lineTo ctx topR.right rect.y
  C.lineTo ctx botR.right bottomY
  C.closePath ctx
  C.fill ctx
  -- white-key columns (lighter)
  for_ pitchList \o -> when (not o.isBlack) $ drawStrip (nx o.offsetX) (nx (o.offsetX + 12)) "rgb(60,60,76)"
  -- subtle group-colour tint down each key range
  for_ keyGroups \zn -> drawStrip (nx zn.lo) (nx zn.hi) ("rgba(" <> zn.rgb <> ",0.09)")
  -- rails
  C.setStrokeStyle ctx "rgb(150,151,170)"
  C.setLineWidth ctx 2.0
  for_ [0.0, 1.0] \x -> perspLine ctx p { x: x, y: 0.0, z: p.minSecs } { x: x, y: 0.0, z: p.maxSecs }
  -- solo highlight
  let goSolo (L.Cons (Tuple ss1 (ProKeysState sp)) srest@(L.Cons (Tuple ss2 _) _)) = do
        when sp.solo.future $ perspBand ctx p ss1 ss2 "rgba(91,137,185,0.3)"
        goSolo srest
      goSolo _ = pure unit
  goSolo zoomAsc
  -- freeform lanes (trill/tremolo/roll, and BRE): grey band on the floor under
  -- the notes, matching 2D's drawLane (each key's lane unioned with the BRE)
  for_ pitchList \o -> do
    let b = laneOf o
        goLane (L.Cons (Tuple s1 (ProKeysState pks1)) rest@(L.Cons (Tuple s2 _) _)) = do
          let active = maybe false _.future (Map.lookup o.pitch pks1.lanes) || pks1.bre.future
          when active $ perspColBand ctx p b.l b.r s1 s2 customize.freeformLane
          goLane rest
        goLane _ = pure unit
    goLane zoomAsc
  -- color-coded strike zone (red / yellow / blue / green / orange key groups)
  -- depth pinned to the same 5-lane reference the other instruments' strike pads
  -- use, so the strike zone is the same height across every instrument
  let zoneHalf = ((1.0 / 5.0) - 0.08) / 2.0 * p.strikeWidth
  for_ keyGroups \zn -> do
    let z1 = p.yToSecs (p.strikeY + zoneHalf)
        z2 = p.yToSecs (p.strikeY - zoneHalf)
        a  = p.xyzToRender { x: nx zn.lo, y: 0.0, z: z1 }
        b  = p.xyzToRender { x: nx zn.hi, y: 0.0, z: z1 }
        cc = p.xyzToRender { x: nx zn.hi, y: 0.0, z: z2 }
        dd = p.xyzToRender { x: nx zn.lo, y: 0.0, z: z2 }
    C.setFillStyle ctx ("rgba(" <> zn.rgb <> ",0.45)")
    C.beginPath ctx
    C.moveTo ctx a.x a.y
    C.lineTo ctx b.x b.y
    C.lineTo ctx cc.x cc.y
    C.lineTo ctx dd.x dd.y
    C.closePath ctx
    C.fill ctx
  -- strike line
  let strikeL = p.xyzToRender { x: 0.0, y: 0.0, z: stuff.time }
      strikeR = p.xyzToRender { x: 1.0, y: 0.0, z: stuff.time }
  C.setStrokeStyle ctx "rgb(220,220,235)"
  C.setLineWidth ctx 2.0
  C.beginPath ctx
  C.moveTo ctx strikeL.x strikeL.y
  C.lineTo ctx strikeR.x strikeR.y
  C.stroke ctx
  -- sustains
  for_ pitchList \o -> do
    let b = laneOf o
        cx = (b.l + b.r) / 2.0
        hwid = (b.r - b.l) * 0.34
        goSus (L.Cons (Tuple s1 (ProKeysState pks1)) rest@(L.Cons (Tuple s2 _) _)) = do
          case Map.lookup o.pitch pks1.notes >>= _.future of
            Nothing -> pure unit
            Just energy -> do
              let s1' = if autoplay then max s1 stuff.time else s1
                  held = autoplay && s1 <= stuff.time && stuff.time < s2
              when (s1' < s2) do
                C.setStrokeStyle ctx "black"
                C.setLineWidth ctx 1.0
                -- white sustain tails for every key (both white and black keys),
                -- brightening to pure white while held; energy stays cyan
                C.setFillStyle ctx (if energy then (if held then energyLit else energyFill) else if held then "white" else "rgb(210,210,210)")
                perspCube ctx p { x1: cx - hwid, x2: cx + hwid, y1: 0.045, y2: 0.0, z1: s1', z2: s2 }
              when held do
                -- light the held key lane from the strike line up
                litStrip b.l b.r "rgba(255,255,255,0.32)"
          goSus rest
        goSus _ = pure unit
    goSus zoomAsc
  -- notes (far to near)
  for_ zoomDesc \(Tuple secs (ProKeysState pks)) -> for_ pitchList \o ->
    case Map.lookup o.pitch pks.notes >>= _.now of
      Nothing -> pure unit
      Just _ -> do
        let futureSecs = secToNum $ secs <> negateDuration stuff.time
            b = laneOf o
        if autoplay && futureSecs <= 0.0
          then when ((-0.1) < futureSecs) do
            -- light the struck key lane from the strike line up (fades out)
            litStrip b.l b.r ("rgba(255,255,255," <> show (0.6 * (futureSecs + 0.1) / 0.1) <> ")")
          else do
            let isEnergy = pks.energy.future
                isGliss = pks.gliss.future
            C.setStrokeStyle ctx (if isGliss then customize.glissandoBorder else if o.isBlack then "rgb(205,205,205)" else "black")
            C.setLineWidth ctx (if isGliss then 2.0 else 1.0)
            C.setFillStyle ctx (if isEnergy then energyFill else if o.isBlack then "#2d2d2d" else "#e6e6e6")
            perspCube ctx p
              { x1: b.l, x2: b.r, y1: (if o.isBlack then 0.07 else 0.09), y2: 0.0
              , z1: secs <> Seconds (-0.012), z2: secs <> Seconds 0.012
              }
  -- shift warning: transparent chevrons on the side the view will shift toward
  case shiftWarning of
    Nothing -> pure unit
    Just w -> do
      let chevX = if w.right then 0.80 else 0.20
          midZ = p.yToSecs (rect.y + rect.height * 0.45)
          pos = p.xyzToRender { x: chevX, y: 0.12, z: midZ }
      C.setFont ctx "bold 40px Varela Round"
      C.setTextAlign ctx C.AlignCenter
      C.setFillStyle ctx "rgba(255,255,255,0.4)"
      C.fillText ctx (if w.right then ">>>" else "<<<") pos.x pos.y
      C.setTextAlign ctx C.AlignLeft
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
