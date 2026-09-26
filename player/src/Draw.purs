module Draw (draw, getWindowDims, numMod, _M, _B) where

import           Prelude

import           Control.MonadZero  (guard)
import           Data.Array         (head, length, uncons)
import           Data.Foldable      (for_)
import           Data.Int           (round, toNumber)
import           Data.Maybe         (Maybe (..))
import           Data.Time.Duration (Seconds (..))
import           Effect             (Effect)
import           Graphics.Canvas    as C

import           Draw.Common        (AppTime (..), Draw, drawImage,
                                     fillRect, onContext, setFillStyle,
                                     showTimestamp, Drawer (..))
import           Draw.Perspective   (perspBoxGeom)
import           Images
import           OnyxMap            as Map
import           Song               (Song (..))
import           Style              (customize)

foreign import getWindowDims :: Effect {width :: Number, height :: Number}
foreign import isNarrowScreen :: Effect Boolean

foreign import numMod :: Number -> Number -> Number

draw :: Draw Unit
draw stuff = do
  dims@{width: windowW, height: windowH} <- getWindowDims
  narrow <- isNarrowScreen
  cdims <- C.getCanvasDimensions stuff.canvas
  when (cdims /= dims) (C.setCanvasDimensions stuff.canvas dims)
  setFillStyle (if stuff.app.settings.blackBackground then "rgb(16,16,22)" else customize.background) stuff
  fillRect { x: 0.0, y: 0.0, width: windowW, height: windowH } stuff
  let song = case stuff.song of Song s -> s
      -- 3D highway layout, computed up front so the overlay can be placed in the
      -- gap above the highways; reused below to size and position the highways.
      countTracks vert = length do
        part <- stuff.app.settings.parts
        fpart <- part.flexParts
        d <- fpart.difficulties
        guard d.enabled
        guard $ fpart.typeVertical == vert
        pure unit
      numVert3D = countTracks true
      numHoriz3D = countTracks false -- vocal tracks (drawn across the top)
      -- leave a gap below the vocal area equal to the vocal area's own height;
      -- with no vocals, still leave a gap one vocal-height tall at the top
      highwayTop3D = max 180 (numHoriz3D * (180 + _M) + numHoriz3D * 180)
      -- divide the remaining width so the highways fill the window
      sidebarRight = _M + _B + _M
      availableTrackWidth = max 1 (round windowW - sidebarRight - _M)
      startX3D = if narrow
        then sidebarRight + (availableTrackWidth - colW3D) / 2
        else sidebarRight
      avail3D = availableTrackWidth
      w3D = if numVert3D <= 0 then 230 else (avail3D - (numVert3D - 1) * _M) / numVert3D
      colW3D = if narrow then min 280 (max 1 w3D) else max 80 w3D
      -- the highways are bottom-anchored and (for narrow columns) shorter than the
      -- available height, so the overlay anchors to the actual box top — the same
      -- geometry the drawers use — to sit just above the highways, not at the
      -- abstract gap boundary highwayTop3D.
      highwayBoxTop3D = (perspBoxGeom startX3D colW3D highwayTop3D (round windowH)).rect.y

  -- Draw timestamp and section name. In 3D the bottom-right corner is taken by a
  -- highway, so the overlay moves up into the empty band between the vocal area
  -- and the instrument highways (anchored just above the highways' top edge).
  setFillStyle customize.timestampColor stuff
  onContext
    (\ctx -> do
      C.setFont ctx customize.timestampFont
      C.setTextAlign ctx C.AlignRight
      let timeY    = if stuff.app.settings.preview3D then highwayBoxTop3D - 12.0 else windowH - 20.0
          sectionY = if stuff.app.settings.preview3D then highwayBoxTop3D - 37.0 else windowH - 45.0
      C.fillText ctx
        (showTimestamp stuff.time)
        (windowW - 20.0)
        timeY
      for_ (Map.lookupLE stuff.time song.sections) \o -> C.fillText ctx
        o.value
        (windowW - 20.0)
        sectionY
    ) stuff

  -- Draw the visible instrument tracks in sequence
  let drawTracks targetX trks = case uncons trks of
        Nothing -> pure targetX
        Just {head: trk, tail: trkt} -> do
          targetX' <- trk targetX
          drawTracks targetX' trkt
      drawSubset vert startPosn someStuff = void $ drawTracks startPosn do
        part <- someStuff.app.settings.parts
        fpart <- part.flexParts
        diff <- fpart.difficulties
        guard $ diff.enabled
        guard $ vert == fpart.typeVertical
        let Drawer d = diff.draw
        pure \i -> d {name: part.partName, icon: fpart.typeIcon, difficulty: diff.diffName} i someStuff
      -- Flat charts use fixed pixel widths. On a phone, center the sole visible
      -- chart in the space to the right of the timeline and scale only if needed.
      mobileWidth = case head do
        part <- stuff.app.settings.parts
        fpart <- part.flexParts
        diff <- fpart.difficulties
        guard $ diff.enabled && fpart.typeVertical
        pure fpart.typeWidth
        of
          Just w -> w
          Nothing -> 1
      mobileScale = min 1.0 (toNumber availableTrackWidth / toNumber mobileWidth)
      mobileX = toNumber sidebarRight + (toNumber availableTrackWidth - toNumber mobileWidth * mobileScale) / 2.0
      drawNonVocals someStuff = if narrow && not stuff.app.settings.preview3D
        then do
          C.save stuff.context
          C.translate stuff.context { translateX: mobileX, translateY: windowH * (1.0 - mobileScale) }
          C.scale stuff.context { scaleX: mobileScale, scaleY: mobileScale }
          drawSubset true 0 someStuff
          C.restore stuff.context
        else drawSubset true startX3D someStuff
      drawVocals someStuff = if narrow
        then do
          C.save stuff.context
          C.beginPath stuff.context
          C.rect stuff.context { x: toNumber sidebarRight, y: 0.0, width: toNumber availableTrackWidth + toNumber _M, height: windowH }
          C.clip stuff.context
          drawSubset false 95 someStuff
          C.restore stuff.context
        else drawSubset false 0 someStuff
  -- first draw everything but vocals
  if stuff.app.settings.preview3D
    then drawNonVocals stuff { track3DWidth = colW3D, track3DTop = highwayTop3D }
    else if stuff.app.settings.staticVert
    then let
      betweenTargets = windowH * 0.65
      Seconds now = stuff.time
      bottomTarget = windowH - toNumber customize.targetPositionVert - numMod (now * customize.trackSpeed) betweenTargets
      topTarget = bottomTarget - betweenTargets
      unseenTarget = bottomTarget + betweenTargets
      drawTarget y = do
        let drawBottom = y + toNumber customize.targetPositionVert
            drawTop = drawBottom - betweenTargets + toNumber _M
        when (0.0 < drawBottom && drawTop < windowH) do
          void $ C.save stuff.context
          void $ C.beginPath stuff.context
          void $ C.rect stuff.context { x: 0.0, y: drawTop, width: windowW, height: drawBottom - drawTop }
          void $ C.clip stuff.context
          drawNonVocals stuff
            { pxToSecsVert = \px -> Seconds $ (toNumber px - windowH + y) / customize.trackSpeed
            , secsToPxVert = \(Seconds secs) -> round $ windowH - y + customize.trackSpeed * secs
            }
          void $ C.restore stuff.context
      in do
        -- TODO just draw once and then copy
        drawTarget bottomTarget
        drawTarget topTarget
        drawTarget unseenTarget
    else drawNonVocals stuff
  -- then draw vocals
  drawVocals stuff

  -- draw the progress bar and buttons on the side
  let playPause = case stuff.app.time of
        Paused  _ -> image_button_play
        Playing _ -> image_button_pause
  drawImage playPause (toNumber _M) (windowH - 2.0 * toNumber _M - 2.0 * toNumber _B) stuff
  drawImage image_button_gear (toNumber _M) (windowH - toNumber _M - toNumber _B) stuff
  let timelineH = windowH - 4.0 * toNumber _M - 2.0 * toNumber _B - 2.0
      filled = unSeconds (stuff.time) / unSeconds song.end
      unSeconds (Seconds s) = s
  setFillStyle customize.progressBorder stuff
  fillRect { x: toNumber _M, y: toNumber _M, width: toNumber _B, height: timelineH + 2.0 } stuff
  setFillStyle customize.progressEmpty stuff
  fillRect { x: toNumber _M + 1.0, y: toNumber _M + 1.0, width: toNumber _B - 2.0, height: timelineH } stuff
  setFillStyle customize.progressFilled stuff
  fillRect
    { x: toNumber _M + 1.0
    , y: toNumber _M + 1.0 + timelineH * (1.0 - filled)
    , width: toNumber _B - 2.0
    , height: timelineH * filled
    } stuff
  setFillStyle customize.progressSection stuff
  for_ (Map.keys song.sections) \secs -> do
    let offset = timelineH - timelineH * (unSeconds secs / unSeconds song.end)
    fillRect
      { x: toNumber _M + toNumber (_B - customize.progressSectionWidth) / 2.0
      , y: toNumber _M + 1.0 + offset
      , width: toNumber customize.progressSectionWidth
      , height: 1.0
      } stuff

-- | Height/width of margins
_M :: Int
_M = customize.marginWidth

-- | Height/width of buttons
_B :: Int
_B = customize.buttonWidth
