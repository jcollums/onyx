module Draw.Protar (drawProtar, drawProtarP, eachChordsWidth) where

import           Prelude

import           Data.Array              (cons, index, range, snoc, unsnoc, uncons, take)
import           Data.Foldable           (for_, foldl)
import           Data.Int                (ceil, round, toNumber)
import           Data.List               as L
import           Data.Maybe              (Maybe (..), fromMaybe, isNothing)
import           Data.Time.Duration      (Seconds (..), negateDuration)
import           Data.Traversable        (for, maximum, sum)
import           Data.Tuple              (Tuple (..), fst, snd)
import           Effect                  (Effect)
import           Graphics.Canvas         as C

import           Draw.Common             (Draw, drawImage, drawLane, fillRect,
                                          secToNum, setFillStyle, drawBeats, BadgeInfo, drawBadgeVertical, setBaseline)
import           Draw.Perspective        (perspBox, perspCube, perspLine, strikePadPath, clipBelow, perspBandsFromMap, perspColBandsFromMap)
import           Images
import           OnyxMap                 as Map
import           Song                    (ChordLine (..), Flex (..),
                                          GuitarNoteType (..), Protar (..),
                                          ProtarNote (..), Song (..),
                                          Sustainable (..), Slide (..))
import           Style                   (customize)

getChordsWidth
  :: C.Context2D -> Protar -> Effect Protar
getChordsWidth ctx (Protar pg) = do
  widths <- for (Map.values pg.chords) $ \x -> let
    f xs = map sum $ for xs \(Tuple line str) -> do
      case line of
        Baseline    -> C.setFont ctx customize.proChordNameFont
        Superscript -> C.setFont ctx customize.proChordNameFontSuperscript
      metrics <- C.measureText ctx str
      pure metrics.width
    in case x of
      SustainEnd -> pure 0.0
      Sustain ps -> f ps
      Note    ps -> f ps
  pure $ Protar pg { chordsWidth = ceil $ fromMaybe 0.0 $ maximum widths }

eachChordsWidth
  :: C.Context2D -> Song -> Effect Song
eachChordsWidth ctx (Song o) = do
  parts <- for o.parts \(Tuple s f@(Flex flex)) -> case flex.protar of
    Nothing -> pure $ Tuple s f
    Just pg -> do
      pg' <- for pg \(Tuple d pgd) -> do
        pgd' <- getChordsWidth ctx pgd
        pure $ Tuple d pgd'
      pure $ Tuple s $ Flex flex { protar = Just pg' }
  pure $ Song o { parts = parts }

drawProtar :: Protar -> BadgeInfo -> Int -> Draw Int
drawProtar (Protar protar) badge startX stuff = do
  windowH <- map round $ C.getCanvasHeight stuff.canvas
  let targetX = if stuff.app.settings.leftyFlip
        then startX
        else startX + protar.chordsWidth
      pxToSecsVert px = stuff.pxToSecsVert (windowH - px) <> stuff.time
      secsToPxVert secs = windowH - stuff.secsToPxVert (secs <> negateDuration stuff.time)
      widthFret = customize.widthProtarFret
      widthHighway = widthFret * protar.strings + 2
      maxSecs = pxToSecsVert $ stuff.minY - 50
      minSecs = pxToSecsVert $ stuff.maxY + 50
      zoomDesc :: forall v m. (Monad m) => Map.Map Seconds v -> (Seconds -> v -> m Unit) -> m Unit
      zoomDesc = Map.zoomDescDo minSecs maxSecs
      zoomAsc :: forall v m. (Monad m) => Map.Map Seconds v -> (Seconds -> v -> m Unit) -> m Unit
      zoomAsc = Map.zoomAscDo minSecs maxSecs
      targetY = secsToPxVert stuff.time
      handedness n = if stuff.app.settings.leftyFlip then protar.strings - 1 - n else n
      lowStrings = if protar.strings <= 6 then 0 else protar.strings - 6
      drawH = stuff.maxY - stuff.minY
      phantomOpacity = 0.5 -- TODO move this to customize
  -- Chord names
  let drawChord = drawChord' $ if stuff.app.settings.leftyFlip
        then toNumber $ startX + widthHighway + 5
        else toNumber $ targetX - 5
      removePiece name = if stuff.app.settings.leftyFlip
        then map (\o -> {piece: o.head, pieces: o.tail}) (uncons name)
        else map (\o -> {piece: o.last, pieces: o.init}) (unsnoc name)
      drawChord' x secs name = case removePiece name of
        Nothing -> pure unit
        Just o -> do
          let ctx = stuff.context
          y <- case fst o.piece of
            Baseline -> do
              C.setFont ctx customize.proChordNameFont
              C.setFillStyle ctx customize.proChordNameColor
              pure $ toNumber $ secsToPxVert secs + 5
            Superscript -> do
              C.setFont ctx customize.proChordNameFontSuperscript
              C.setFillStyle ctx customize.proChordNameColor
              pure $ toNumber $ secsToPxVert secs - 3
          void $ C.setTextAlign ctx $ if stuff.app.settings.leftyFlip
            then C.AlignLeft
            else C.AlignRight
          void $ C.fillText ctx (snd o.piece) x y
          metrics <- C.measureText ctx (snd o.piece)
          let x' = if stuff.app.settings.leftyFlip
                then x + metrics.width
                else x - metrics.width
          drawChord' x' secs o.pieces
  -- 1. draw chords that end before now
  Map.zoomDescDo minSecs stuff.time protar.chords \secs e -> case e of
    Sustain _ -> pure unit
    Note c -> drawChord secs c
    SustainEnd -> case Map.lookupLT secs protar.chords of
      -- TODO process beforehand to remove the lookup here
      Just { value: Sustain c } -> drawChord secs c
      _ -> pure unit -- shouldn't happen
  -- 2. draw chords sticking at now
  case Map.lookupLE stuff.time protar.chords of
    Just { value: Sustain c } -> drawChord stuff.time c
    _ -> pure unit
  -- 3. draw chords that start after now
  Map.zoomDescDo stuff.time maxSecs protar.chords \secs e -> case e of
    SustainEnd -> pure unit
    Sustain c  -> drawChord secs c
    Note    c  -> drawChord secs c
  -- Highway
  setFillStyle customize.highway stuff
  fillRect { x: toNumber targetX, y: toNumber stuff.minY, width: toNumber widthHighway, height: toNumber drawH } stuff
  -- Solo highway
  setFillStyle customize.highwaySolo stuff
  let startsAsTrue bools = case Map.lookupLE minSecs bools of
        Nothing           -> false
        Just { value: v } -> v
      zoomEdges bools
        = L.fromFoldable
        $ cons (Tuple minSecs $ startsAsTrue bools)
        $ flip snoc (Tuple maxSecs false)
        $ Map.doTupleArray (zoomAsc bools)
      drawSolos L.Nil            = pure unit
      drawSolos (L.Cons _ L.Nil) = pure unit
      drawSolos (L.Cons (Tuple s1 b1) rest@(L.Cons (Tuple s2 _) _)) = do
        let y1 = secsToPxVert s1
            y2 = secsToPxVert s2
        when b1 $ for_ (map (\i -> i * widthFret + 2) $ range 0 (protar.strings - 1)) \offsetX -> do
          fillRect { x: toNumber $ targetX + offsetX, y: toNumber y2, width: toNumber $ widthFret - 2, height: toNumber $ y1 - y2 } stuff
        drawSolos rest
  drawSolos $ zoomEdges protar.solo
  -- Solo edges
  zoomDesc protar.solo \secs _ -> do
    let y = secsToPxVert secs
    setFillStyle customize.highwaySoloEdge stuff
    fillRect { x: toNumber targetX, y: toNumber y, width: toNumber widthHighway, height: 1.0 } stuff
  -- Arpeggios
  setFillStyle "rgba(255,255,255,0.3)" stuff -- TODO move color to customize
  drawSolos $ zoomEdges protar.arpeggio
  -- Beats
  drawBeats secsToPxVert
    { x: targetX
    , width: widthHighway
    , minSecs: minSecs
    , maxSecs: maxSecs
    } stuff
  -- Railings
  setFillStyle customize.highwayRailing stuff
  for_ (map (\i -> i * widthFret) $ range 0 protar.strings) \offsetX -> do
    fillRect { x: toNumber $ targetX + offsetX, y: toNumber stuff.minY, width: 1.0, height: toNumber drawH } stuff
  setFillStyle customize.highwayDivider stuff
  for_ (map (\i -> i * widthFret + 1) $ range 0 protar.strings) \offsetX -> do
    fillRect { x: toNumber $ targetX + offsetX, y: toNumber stuff.minY, width: 1.0, height: toNumber drawH } stuff
  -- Lanes
  let colors' =
        [ { c: _.s6, lane: _.s6, x: handedness (0    + lowStrings) * widthFret + 1, strum: image_gem_red_pro   , hopo: image_gem_red_pro_hopo   , tap: image_gem_red_pro_tap
          , shades: customize.sustainRed, target: image_highway_protar_target_red
          }
        , { c: _.s5, lane: _.s5, x: handedness (1    + lowStrings) * widthFret + 1, strum: image_gem_green_pro , hopo: image_gem_green_pro_hopo , tap: image_gem_green_pro_tap
          , shades: customize.sustainGreen, target: image_highway_protar_target_green
          }
        , { c: _.s4, lane: _.s4, x: handedness (2    + lowStrings) * widthFret + 1, strum: image_gem_orange_pro, hopo: image_gem_orange_pro_hopo, tap: image_gem_orange_pro_tap
          , shades: customize.sustainOrange, target: image_highway_protar_target_orange
          }
        , { c: _.s3, lane: _.s3, x: handedness (3    + lowStrings) * widthFret + 1, strum: image_gem_blue_pro  , hopo: image_gem_blue_pro_hopo  , tap: image_gem_blue_pro_tap
          , shades: customize.sustainBlue, target: image_highway_protar_target_blue
          }
        , { c: _.s2, lane: _.s2, x: handedness (4    + lowStrings) * widthFret + 1, strum: image_gem_yellow_pro, hopo: image_gem_yellow_pro_hopo, tap: image_gem_yellow_pro_tap
          , shades: customize.sustainYellow, target: image_highway_protar_target_yellow
          }
        , { c: _.s1, lane: _.s1, x: handedness (5    + lowStrings) * widthFret + 1, strum: image_gem_purple_pro, hopo: image_gem_purple_pro_hopo, tap: image_gem_purple_pro_tap
          , shades: customize.sustainPurple, target: image_highway_protar_target_purple
          }
        , { c: _.s7, lane: _.s7, x: handedness ((-1) + lowStrings) * widthFret + 1, strum: image_gem_purple_pro, hopo: image_gem_purple_pro_hopo, tap: image_gem_purple_pro_tap
          , shades: customize.sustainPurple, target: image_highway_protar_target_purple
          }
        , { c: _.s8, lane: _.s8, x: handedness ((-2) + lowStrings) * widthFret + 1, strum: image_gem_yellow_pro, hopo: image_gem_yellow_pro_hopo, tap: image_gem_yellow_pro_tap
          , shades: customize.sustainYellow, target: image_highway_protar_target_yellow
          }
        ]
      colors = take protar.strings colors'
  for_ colors \{x: offsetX, lane: gem} -> let
    thisLane = Map.union protar.bre $ gem protar.lanes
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
        { x: targetX + offsetX + 1
        , y: y2
        , width: widthFret - 2
        , height: y1 - y2
        } stuff
      drawLanes rest
    in drawLanes laneEdges
  -- Target
  for_ colors \{x: offsetX, target: targetImage} -> do
    drawImage targetImage (toNumber $ targetX + offsetX) (toNumber targetY - 5.0) stuff
  -- Sustains
  for_ colors \{ c: getColor, x: offsetX, shades: normalShades } -> do
    let thisColor = getColor protar.notes
        isEnergy secs = case Map.lookupLE secs protar.energy of
          Nothing           -> false
          Just { value: v } -> v
        hitAtY = if stuff.app.settings.autoplay then targetY else stuff.maxY + 50
        drawSustainBlock ystart yend energy note = when ((ystart < hitAtY || yend < hitAtY) && not note.phantom) do
          let ystart' = min ystart hitAtY
              yend'   = min yend   hitAtY
              sustaining = stuff.app.settings.autoplay && (targetY < ystart || targetY < yend)
              shades =
                if energy                   then customize.sustainEnergy
                else if isNothing note.fret then customize.sustainProtarMute
                else                             normalShades
              h = yend' - ystart' + 1
          setFillStyle shades.light stuff
          fillRect { x: toNumber $ targetX + offsetX + 12, y: toNumber ystart', width: 1.0, height: toNumber h } stuff
          setFillStyle shades.normal stuff
          fillRect { x: toNumber $ targetX + offsetX + 13, y: toNumber ystart', width: 5.0, height: toNumber h } stuff
          setFillStyle shades.dark stuff
          fillRect { x: toNumber $ targetX + offsetX + 18, y: toNumber ystart', width: 1.0, height: toNumber h } stuff
          setFillStyle customize.sustainBorder stuff
          fillRect { x: toNumber $ targetX + offsetX + 11, y: toNumber ystart', width: 1.0, height: toNumber h } stuff
          fillRect { x: toNumber $ targetX + offsetX + 19, y: toNumber ystart', width: 1.0, height: toNumber h } stuff
          fillRect
            { x: toNumber $ targetX + offsetX + 11
            , y: toNumber ystart'
            , width: 9.0
            , height: 1.0
            } stuff
          case note.slide of
            Nothing -> pure unit
            Just slide -> C.strokePath (stuff.context) case slide of
              SlideDown -> do
                C.moveTo (stuff.context) (toNumber $ targetX + offsetX) (toNumber ystart)
                C.lineTo (stuff.context) (toNumber $ targetX + offsetX + widthFret) (toNumber yend)
              SlideUp -> do
                C.moveTo (stuff.context) (toNumber $ targetX + offsetX + widthFret) (toNumber ystart)
                C.lineTo (stuff.context) (toNumber $ targetX + offsetX) (toNumber yend)
          when sustaining do
            setFillStyle shades.light stuff
            fillRect { x: toNumber $ targetX + offsetX + 1, y: toNumber $ targetY - 4, width: toNumber $ widthFret - 1, height: 8.0 } stuff

        go Nothing L.Nil = pure unit
        go sust (L.Cons (Tuple secs v) rest) = do
          case sust of
            Nothing -> pure unit
            Just (Tuple secsStart o) -> drawSustainBlock (secsToPxVert secs) (secsToPxVert secsStart) (isEnergy secsStart) o
          let newSustain = case v of
                Sustain (ProtarNote o) -> Just (Tuple secs o)
                _                      -> Nothing
          go newSustain rest
        go (Just (Tuple secsStart o)) L.Nil = do
          drawSustainBlock stuff.minY (secsToPxVert secsStart) (isEnergy secsStart) o

        startSustain = case Map.lookupLT (pxToSecsVert stuff.maxY) thisColor of
          Just { key: secsStart, value: Sustain (ProtarNote o) } -> Just (Tuple secsStart o)
          _                                                      -> Nothing

    go startSustain $ L.fromFoldable $ Map.doTupleArray (zoomAsc thisColor)
  -- Phantom notes held during arpeggio (now)
  let withNoteStart (Note    (ProtarNote o)) f = f o
      withNoteStart (Sustain (ProtarNote o)) f = f o
      withNoteStart SustainEnd               _ = pure unit

      fretImage i = case index protarFrets i of
        Just x  -> x
        Nothing -> image_pro_fret_00 -- whatever

      getImages color isEnergy note = case note.fret of
        Just fret -> let
          base = case note.noteType of
            Strum -> if isEnergy then image_gem_energy_pro      else color.strum
            HOPO  -> if isEnergy then image_gem_energy_pro_hopo else color.hopo
            Tap   -> if isEnergy then image_gem_energy_pro_tap  else color.tap
          in [base, fretImage fret]
        Nothing -> let
          base = case note.noteType of
            Strum -> if isEnergy then image_gem_energy_mute      else image_gem_mute
            HOPO  -> if isEnergy then image_gem_energy_mute_hopo else image_gem_mute_hopo
            Tap   -> if isEnergy then image_gem_energy_mute_tap  else image_gem_mute_tap
          in [base]
  case Map.lookupLE stuff.time protar.arpeggio of
    Just { key: arpTime, value: true } -> do
      C.setGlobalAlpha stuff.context phantomOpacity
      for_ colors \color -> do
        case Map.lookup arpTime $ color.c protar.notes of
          Just evt -> withNoteStart evt \obj -> do
            for_ (getImages color false obj) \img -> do
              drawImage img (toNumber $ targetX + color.x) (toNumber $ secsToPxVert stuff.time - 10) stuff
          Nothing -> pure unit
      C.setGlobalAlpha stuff.context 1.0
    _ -> pure unit
  -- Notes
  for_ colors \color -> do
    let offsetX = color.x
    zoomDesc (color.c protar.notes) \secs evt -> withNoteStart evt \obj -> do
      let futureSecs = secToNum $ secs <> negateDuration stuff.time
      unless (obj.phantom && futureSecs <= 0.0) do
        when obj.phantom $ C.setGlobalAlpha stuff.context phantomOpacity
        if stuff.app.settings.autoplay && futureSecs <= 0.0
          then do
            -- note is in the past or being hit now
            if (-0.1) < futureSecs
              then do
                setFillStyle (color.shades.hit $ (futureSecs + 0.1) / 0.05) stuff
                fillRect { x: toNumber $ targetX + offsetX + 1, y: toNumber $ targetY - 4, width: toNumber $ widthFret - 1, height: 8.0 } stuff
              else pure unit
          else do
            let y = secsToPxVert secs
                isEnergy = not obj.phantom && case Map.lookupLE secs protar.energy of
                  Just {value: bool} -> bool
                  Nothing            -> false
            for_ (getImages color isEnergy obj) \img -> do
              drawImage img (toNumber $ targetX + offsetX) (toNumber $ y - 10) stuff
        when obj.phantom $ C.setGlobalAlpha stuff.context 1.0
  -- Draw badge below target
  drawBadgeVertical badge targetX widthHighway stuff
  -- Return targetX of next track
  pure $ startX + protar.chordsWidth + widthHighway + customize.marginWidth

-- | 3D perspective Pro Guitar: string lanes with colored gems carrying fret
-- | numbers. No trapezoid clip (leaves the left margin free for chord names).
-- | TODO: chord names, slides, arpeggios, phantom notes.
drawProtarP :: Protar -> BadgeInfo -> Int -> Draw Int
drawProtarP (Protar protar) badge startX stuff = do
  let ctx = stuff.context
      perspWidth = stuff.track3DWidth
      p = perspBox startX perspWidth stuff.track3DTop stuff.maxY 0.78 stuff.time
      rect = p.rect
      bottomY = rect.y + rect.height
      autoplay = stuff.app.settings.autoplay
      numLanes = protar.strings
      nLanes = toNumber numLanes
      lowStrings = if protar.strings <= 6 then 0 else protar.strings - 6
      handed n = if stuff.app.settings.leftyFlip then numLanes - 1 - n else n
      laneW = 1.0 / nLanes
      laneBounds idx = let li = toNumber (handed idx) in { l: li * laneW + laneW * 0.14, r: (li + 1.0) * laneW - laneW * 0.14 }
      energyFill = "#6cf7c6"
      energyLit  = "#a5fae0" -- lightened cyan for a held energy (overdrive) tail
      isEnergyAt secs = case Map.lookupLE secs protar.energy of
        Just { value: b } -> b
        Nothing           -> false
      -- One descriptor per string. Colours are the standard Pro Guitar string
      -- palette (s6 low-E red, s5 green, s4 orange, s3 blue, s2 yellow, s1 high-E
      -- purple; s7/s8 are 7/8-string extensions). `i` is the on-screen lane index
      -- (0-based from the left; negative for the extra low strings, offset later
      -- by lowStrings so a 6-string chart starts at lane 0).
      -- `c` reads the notes map, `lane` the freeform-lanes map; separate fields
      -- with separate accessor literals so the accessor isn't monomorphized to
      -- one of ProtarEach (Sustainable ..) / ProtarEach (Map Seconds Boolean).
      allStringColors =
        [ { c: _.s6, lane: _.s6, i: 0,    fill: "#e55050", shades: customize.sustainRed }
        , { c: _.s5, lane: _.s5, i: 1,    fill: "#51e84e", shades: customize.sustainGreen }
        , { c: _.s4, lane: _.s4, i: 2,    fill: "#e8ad19", shades: customize.sustainOrange }
        , { c: _.s3, lane: _.s3, i: 3,    fill: "#2c8eea", shades: customize.sustainBlue }
        , { c: _.s2, lane: _.s2, i: 4,    fill: "#e1ea2c", shades: customize.sustainYellow }
        , { c: _.s1, lane: _.s1, i: 5,    fill: "#b14fd6", shades: customize.sustainPurple }
        , { c: _.s7, lane: _.s7, i: (-1), fill: "#b14fd6", shades: customize.sustainPurple }
        , { c: _.s8, lane: _.s8, i: (-2), fill: "#e1ea2c", shades: customize.sustainYellow }
        ]
      strings = take protar.strings allStringColors
      laneOfCol col = laneBounds (col.i + lowStrings)
      drawTail col s1 s2 obj = do
        let b = laneOfCol col
            cx = (b.l + b.r) / 2.0
            hw = (b.r - b.l) * 0.30
            s1' = if autoplay then max s1 stuff.time else s1
            energy = isEnergyAt s1
            held = autoplay && s1 <= stuff.time && stuff.time < s2
            tailRec = { x1: cx - hw, x2: cx + hw, y1: 0.05, y2: 0.0, z1: s1', z2: s2 }
        when (s1' < s2) do
          C.setStrokeStyle ctx "black"
          C.setLineWidth ctx 1.5
          C.setFillStyle ctx (if energy then (if held then energyLit else energyFill)
                              else if held then (if isNothing obj.fret then "#cccccc" else col.shades.light)
                              else (if isNothing obj.fret then "#8a8a8a" else col.fill))
          perspCube ctx p tailRec
          -- brighten the held tail a touch
          when (held && not energy) do
            C.setFillStyle ctx "rgba(255,255,255,0.3)"
            perspCube ctx p tailRec
          -- slide: a diagonal across the lane over the sustain's length
          case obj.slide of
            Nothing -> pure unit
            Just sl -> do
              C.setStrokeStyle ctx "white"
              C.setLineWidth ctx 2.5
              case sl of
                SlideDown -> perspLine ctx p { x: b.l, y: 0.06, z: s2 } { x: b.r, y: 0.06, z: s1' }
                SlideUp   -> perspLine ctx p { x: b.r, y: 0.06, z: s2 } { x: b.l, y: 0.06, z: s1' }
          -- light up the strike zone while held
          when held do
            C.setFillStyle ctx col.shades.light
            strikePadPath ctx p b.l b.r
            C.fill ctx
      -- draw a gem (cube + fret number / X) for column col at time z
      drawGemAt col z obj = do
        let b = laneOfCol col
            z1 = z <> Seconds (-0.013)
            z2 = z <> Seconds 0.013
        C.setStrokeStyle ctx (case obj.noteType of
          HOPO -> "rgb(210,210,210)"
          _    -> "black")
        C.setLineWidth ctx 1.5
        -- fret gem fill: cyan during star power, grey #8a8a8a for a mute (no fret), else the string colour
        C.setFillStyle ctx (if isEnergyAt z then energyFill else if isNothing obj.fret then "#8a8a8a" else col.fill)
        perspCube ctx p { x1: b.l, x2: b.r, y1: 0.09, y2: 0.0, z1: z1, z2: z2 }
        -- Fret number (or "X" for a mute) drawn as text centred on the gem's
        -- front face. Project the front face's bottom/top centre (fb/ft) and its
        -- left/right edges at mid-height (le/re): (cx,cy) is the face centre and
        -- `w` its on-screen width, which scales the font (~0.62 w) and the stroke
        -- outline (~0.08 w). Skip when the gem is too small to read (w <= 6 px).
        let midX = (b.l + b.r) / 2.0
            fb = p.xyzToRender { x: midX, y: 0.0,   z: z1 }
            ft = p.xyzToRender { x: midX, y: 0.09,  z: z1 }
            le = p.xyzToRender { x: b.l,  y: 0.045, z: z1 }
            re = p.xyzToRender { x: b.r,  y: 0.045, z: z1 }
            cx = (fb.x + ft.x) / 2.0
            cy = (fb.y + ft.y) / 2.0
            w  = re.x - le.x
            label = case obj.fret of
              Just n  -> show n
              Nothing -> "X"
        when (w > 6.0) do
          C.setFont ctx (show (round (w * 0.62)) <> "px Varela Round")
          C.setTextAlign ctx C.AlignCenter
          setBaseline ctx "middle"
          C.setLineWidth ctx (max 1.5 (w * 0.08))
          C.setStrokeStyle ctx "black"
          C.strokeText ctx label cx cy
          C.setFillStyle ctx "white"
          C.fillText ctx label cx cy
          C.setTextAlign ctx C.AlignLeft
          setBaseline ctx "alphabetic"
      drawHead col secs obj = do
        let futureSecs = secToNum $ secs <> negateDuration stuff.time
        if obj.phantom
          then when (futureSecs > 0.0) do
            -- phantom (ghost) note: faded, and vanishes once it reaches the strike
            C.setGlobalAlpha ctx 0.5
            drawGemAt col secs obj
            C.setGlobalAlpha ctx 1.0
          else if autoplay && futureSecs <= 0.0
            then when ((-0.1) < futureSecs) do
              let b = laneOfCol col
              C.setFillStyle ctx (col.shades.hit $ (futureSecs + 0.1) / 0.05)
              strikePadPath ctx p b.l b.r
              C.fill ctx
            else case obj.noteType of
              Tap -> do
                -- tap: a normal note, semi-transparent (Pro Guitar HOPOs aren't
                -- drawn smaller, so size is kept for the fret number)
                C.setGlobalAlpha ctx 0.5
                drawGemAt col secs obj
                C.setGlobalAlpha ctx 1.0
              _ -> drawGemAt col secs obj
  C.save ctx
  -- clip only the top edge (hides overshoot) but leave side margins for chords
  clipBelow ctx p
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
  perspBandsFromMap ctx p protar.solo "rgba(91,137,185,0.3)"
  -- arpeggio highlight: translucent overlay over the highway during arpeggio regions
  let arpStart = case Map.lookupLE p.minSecs protar.arpeggio of
        Just { value: v } -> v
        Nothing           -> false
      arpList = L.fromFoldable $
        [ Tuple p.minSecs arpStart ]
        <> Map.doTupleArray (Map.zoomAscDo p.minSecs p.maxSecs protar.arpeggio)
        <> [ Tuple p.maxSecs false ]
      goArp (L.Cons (Tuple s1 b1) rest@(L.Cons (Tuple s2 _) _)) = do
        when b1 do
          let a  = p.xyzToRender { x: 0.0, y: 0.0, z: s2 }
              bb = p.xyzToRender { x: 1.0, y: 0.0, z: s2 }
              cc = p.xyzToRender { x: 1.0, y: 0.0, z: s1 }
              dd = p.xyzToRender { x: 0.0, y: 0.0, z: s1 }
          C.setFillStyle ctx "rgba(255,255,255,0.16)"
          C.beginPath ctx
          C.moveTo ctx a.x a.y
          C.lineTo ctx bb.x bb.y
          C.lineTo ctx cc.x cc.y
          C.lineTo ctx dd.x dd.y
          C.closePath ctx
          C.fill ctx
        goArp rest
      goArp _ = pure unit
  goArp arpList
  -- freeform lanes (trill/tremolo/roll, and BRE): grey band on the floor under
  -- the notes, matching 2D's drawLane (each string's lane unioned with the BRE)
  for_ strings \col -> do
    let b = laneOfCol col
        thisLane = Map.union protar.bre $ col.lane protar.lanes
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
  -- per-string colour target pads
  C.setStrokeStyle ctx "black"
  C.setLineWidth ctx 1.0
  for_ strings \col -> do
    let b = laneOfCol col
    C.setFillStyle ctx col.fill
    strikePadPath ctx p b.l b.r
    C.fill ctx
    C.stroke ctx
  -- sustain tails
  for_ strings \col -> do
    let evMap = col.c protar.notes
        evs = L.fromFoldable $ Map.doTupleArray (Map.zoomAscDo p.minSecs p.maxSecs evMap)
        goSus mst lst = case lst of
          L.Nil -> case mst of
            Just (Tuple s1 o) -> drawTail col s1 p.maxSecs o
            Nothing -> pure unit
          L.Cons (Tuple secs v) rest -> do
            case mst of
              Just (Tuple s1 o) -> drawTail col s1 secs o
              Nothing -> pure unit
            goSus (case v of
              Sustain (ProtarNote o) -> Just (Tuple secs o)
              _                      -> Nothing) rest
        startSus = case Map.lookupLT p.minSecs evMap of
          Just { key: s, value: Sustain (ProtarNote o) } -> Just (Tuple s o)
          _                                              -> Nothing
    goSus startSus evs
  -- note heads (far to near)
  for_ strings \col -> do
    Map.zoomDescDo p.minSecs p.maxSecs (col.c protar.notes) \secs v -> case v of
      Note (ProtarNote o)    -> drawHead col secs o
      Sustain (ProtarNote o) -> drawHead col secs o
      SustainEnd             -> pure unit
  -- during an active arpeggio, show the held chord shape (ghosted) at the strike
  case Map.lookupLE stuff.time protar.arpeggio of
    Just { value: true, key: arpTime } -> do
      C.setGlobalAlpha ctx 0.5
      for_ strings \col -> case Map.lookup arpTime (col.c protar.notes) of
        Just (Note (ProtarNote o))    -> drawGemAt col stuff.time o
        Just (Sustain (ProtarNote o)) -> drawGemAt col stuff.time o
        _                             -> pure unit
      C.setGlobalAlpha ctx 1.0
    _ -> pure unit
  -- chord names, beside the highway, scrolling with their chords
  Map.zoomDescDo p.minSecs p.maxSecs protar.chords \secs ev -> do
    let pieces = case ev of
          Note ps    -> ps
          Sustain ps -> ps
          SustainEnd -> []
    case pieces of
      [] -> pure unit
      _  -> do
        let name = foldl (\acc (Tuple _ s) -> acc <> s) "" pieces
            lp = p.xyzToRender { x: 0.0, y: 0.0, z: secs }
            rp = p.xyzToRender { x: 1.0, y: 0.0, z: secs }
            fullW = rp.x - lp.x
            fontPx = round (fullW * 0.08)
            leftie = stuff.app.settings.leftyFlip
            ex = if leftie then rp.x + 4.0 else lp.x - 4.0
        when (fontPx >= 7) do
          C.setFont ctx (show fontPx <> "px Varela Round")
          C.setTextAlign ctx (if leftie then C.AlignLeft else C.AlignRight)
          setBaseline ctx "middle"
          C.setLineWidth ctx 2.0
          C.setStrokeStyle ctx "black"
          C.strokeText ctx name ex lp.y
          C.setFillStyle ctx "white"
          C.fillText ctx name ex lp.y
          C.setTextAlign ctx C.AlignLeft
          setBaseline ctx "alphabetic"
  -- top fade (the overshoot above the box is already clipped by clipBelow);
  -- matches the app background — black when that setting is on, else 54,59,123
  let bgFade = if stuff.app.settings.blackBackground then "16,16,22" else "54,59,123"
  fadeGrad <- C.createLinearGradient ctx { x0: rect.x, y0: rect.y, x1: rect.x, y1: rect.y + rect.height * 0.30 }
  C.addColorStop fadeGrad 0.0 ("rgba(" <> bgFade <> ",1.0)")
  C.addColorStop fadeGrad 1.0 ("rgba(" <> bgFade <> ",0.0)")
  C.setGradientFillStyle ctx fadeGrad
  C.fillRect ctx { x: rect.x, y: rect.y, width: rect.width, height: rect.height * 0.30 }
  C.restore ctx
  drawBadgeVertical badge startX perspWidth stuff
  pure $ startX + perspWidth + customize.marginWidth
