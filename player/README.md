An HTML5 Canvas app for viewing and playing back Rock Band songs,
written in [PureScript](http://www.purescript.org/).

Currently built with `purs 0.12.5`.

To build:

```bash
[sudo] npm install -g purescript pulp psc-package
psc-package build
make # or make minify to also run closure compiler
```

This generates `app.min.js` in the `www/` directory.
The `www/` contents are then stored inside the `onyx` executable
(via [`file-embed`](https://hackage.haskell.org/package/file-embed)).

`onyx` performs the initial work of processing the audio and MIDI into a convenient form,
and then spits out a self-contained folder for a song's preview app.

`index.html` loads `song.js` (the note data) and `audio.js` (which declares the
song's audio), then `app.min.js`. There are two audio modes:

* **Embedded** (default). `audio.js` picks and pulls in `audio-ogg.js` or
  `audio-mp3.js` — each the pre-mixed stereo render base64-encoded into a
  `window.audioBin`. Self-contained, works from `file://`, but bakes a
  per-song transcoded copy of the audio into the output.
* **External** (`onyx web-player --audio-external`). `audio.js` is instead a
  `window.onyxAudio` manifest listing external audio files and their per-channel
  pan/vol. The player fetches them and reproduces the mix live (see
  `MultiTrackAudio` in `src/Audio.js`), so a MoggPlan ships just the demuxed
  multichannel `audio.ogg` — no stereo mix, no re-encode. Needs a real origin
  (served over http/preview://, not `file://`) since it fetches the audio.

So an embedded-mode folder contains `song.js`, `audio.js`, `audio-ogg.js`,
`audio-mp3.js`, and everything from `www/`; an external-mode folder contains
`song.js`, `audio.js`, `audio.ogg`, and everything from `www/`.
