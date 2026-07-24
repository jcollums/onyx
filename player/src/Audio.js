"use strict";

// module Audio

/** @preserve
uses binary base64 library by beatgammit
https://github.com/beatgammit/base64-js
MIT licensed
 */

var b64 = (function(){
  'use strict';

  var lookup = []
  var revLookup = []
  var Arr = typeof Uint8Array !== 'undefined' ? Uint8Array : Array

  var code = 'ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/'
  for (var i = 0, len = code.length; i < len; ++i) {
    lookup[i] = code[i]
    revLookup[code.charCodeAt(i)] = i
  }

  // Support decoding URL-safe base64 strings, as Node.js does.
  // See: https://en.wikipedia.org/wiki/Base64#URL_applications
  revLookup['-'.charCodeAt(0)] = 62
  revLookup['_'.charCodeAt(0)] = 63

  function getLens (b64) {
    var len = b64.length

    if (len % 4 > 0) {
      throw new Error('Invalid string. Length must be a multiple of 4')
    }

    // Trim off extra bytes after placeholder bytes are found
    // See: https://github.com/beatgammit/base64-js/issues/42
    var validLen = b64.indexOf('=')
    if (validLen === -1) validLen = len

    var placeHoldersLen = validLen === len
      ? 0
      : 4 - (validLen % 4)

    return [validLen, placeHoldersLen]
  }

  // base64 is 4/3 + up to two characters of the original data
  function byteLength (b64) {
    var lens = getLens(b64)
    var validLen = lens[0]
    var placeHoldersLen = lens[1]
    return ((validLen + placeHoldersLen) * 3 / 4) - placeHoldersLen
  }

  function _byteLength (b64, validLen, placeHoldersLen) {
    return ((validLen + placeHoldersLen) * 3 / 4) - placeHoldersLen
  }

  function toByteArray (b64) {
    var tmp
    var lens = getLens(b64)
    var validLen = lens[0]
    var placeHoldersLen = lens[1]

    var arr = new Arr(_byteLength(b64, validLen, placeHoldersLen))

    var curByte = 0

    // if there are placeholders, only get up to the last complete 4 chars
    var len = placeHoldersLen > 0
      ? validLen - 4
      : validLen

    for (var i = 0; i < len; i += 4) {
      tmp =
        (revLookup[b64.charCodeAt(i)] << 18) |
        (revLookup[b64.charCodeAt(i + 1)] << 12) |
        (revLookup[b64.charCodeAt(i + 2)] << 6) |
        revLookup[b64.charCodeAt(i + 3)]
      arr[curByte++] = (tmp >> 16) & 0xFF
      arr[curByte++] = (tmp >> 8) & 0xFF
      arr[curByte++] = tmp & 0xFF
    }

    if (placeHoldersLen === 2) {
      tmp =
        (revLookup[b64.charCodeAt(i)] << 2) |
        (revLookup[b64.charCodeAt(i + 1)] >> 4)
      arr[curByte++] = tmp & 0xFF
    }

    if (placeHoldersLen === 1) {
      tmp =
        (revLookup[b64.charCodeAt(i)] << 10) |
        (revLookup[b64.charCodeAt(i + 1)] << 4) |
        (revLookup[b64.charCodeAt(i + 2)] >> 2)
      arr[curByte++] = (tmp >> 8) & 0xFF
      arr[curByte++] = tmp & 0xFF
    }

    return arr
  }

  function tripletToBase64 (num) {
    return lookup[num >> 18 & 0x3F] +
      lookup[num >> 12 & 0x3F] +
      lookup[num >> 6 & 0x3F] +
      lookup[num & 0x3F]
  }

  function encodeChunk (uint8, start, end) {
    var tmp
    var output = []
    for (var i = start; i < end; i += 3) {
      tmp =
        ((uint8[i] << 16) & 0xFF0000) +
        ((uint8[i + 1] << 8) & 0xFF00) +
        (uint8[i + 2] & 0xFF)
      output.push(tripletToBase64(tmp))
    }
    return output.join('')
  }

  function fromByteArray (uint8) {
    var tmp
    var len = uint8.length
    var extraBytes = len % 3 // if we have 1 byte left, pad 2 bytes
    var parts = []
    var maxChunkLength = 16383 // must be multiple of 3

    // go through the array every three bytes, we'll deal with trailing stuff later
    for (var i = 0, len2 = len - extraBytes; i < len2; i += maxChunkLength) {
      parts.push(encodeChunk(
        uint8, i, (i + maxChunkLength) > len2 ? len2 : (i + maxChunkLength)
      ))
    }

    // pad the end with zeros, but make sure to not forget the extra bytes
    if (extraBytes === 1) {
      tmp = uint8[len - 1]
      parts.push(
        lookup[tmp >> 2] +
        lookup[(tmp << 4) & 0x3F] +
        '=='
      )
    } else if (extraBytes === 2) {
      tmp = (uint8[len - 2] << 8) + uint8[len - 1]
      parts.push(
        lookup[tmp >> 10] +
        lookup[(tmp >> 4) & 0x3F] +
        lookup[(tmp << 2) & 0x3F] +
        '='
      )
    }

    return parts.join('')
  }

  return {
    byteLength: byteLength,
    toByteArray: toByteArray,
    fromByteArray: fromByteArray,
  };
})();

// Mixing model — a direct port of Onyx.Audio.applyPansVols (Onyx/Audio.hs).
// Each channel of each source is placed into the stereo field with
// constant-power panning and a decibel volume, then all channels are summed.
// Replicating this in the browser is what lets the web player consume the
// ORIGINAL multichannel audio (a decrypted mogg, or several separated stems)
// instead of a single pre-mixed stereo file baked at export time.

// Constant power panning: http://dsp.stackexchange.com/a/21736
// pan is -1 (hard left) .. 0 (center) .. 1 (hard right).
function stereoPanRatios(pan){
  var theta = pan * (Math.PI / 4);
  var k = Math.SQRT1_2; // sqrt(2)/2
  return { l: k * (Math.cos(theta) - Math.sin(theta)), r: k * (Math.cos(theta) + Math.sin(theta)) };
}

// vol is in decibels; convert to a linear amplitude ratio.
function volRatio(volDB){
  return Math.pow(10, volDB / 20);
}

// buffers: array of decoded AudioBuffers (parallel to specs).
// specs: array of per-source channel specs; each is an array of {pan, vol}
//   whose length matches that source's channel count. A null/mismatched spec
//   falls back to a straight connect (best effort) so audio never goes silent.
function MultiTrackAudio(audioContext, buffers, specs){
  var self = this;
  self.audioContext = audioContext;
  self.buffers = buffers;
  self.specs = specs;
  self.duration = buffers.reduce(function(m, b){ return Math.max(m, b.duration); }, 0);
  self.stop = function(){};

  // fix for ios safari
  window.addEventListener('touchstart', function(){
    audioContext.resume();
  });

  self.playFrom = function(t, cb){
    // browsers start the context suspended until a user gesture; nudge it so
    // autostart (and post-gesture playback) actually produces sound
    if (audioContext.state === 'suspended') {
      audioContext.resume();
    }
    if (t >= self.duration) {
      self.stop = function(){};
      cb();
      return;
    }

    // One stereo merger for the whole mix; every source's channels fan into it.
    var merger = audioContext.createChannelMerger(2);
    merger.connect(audioContext.destination);

    var sources = [];
    for (var s = 0; s < self.buffers.length; s++) {
      var buf = self.buffers[s];
      var spec = self.specs[s];
      var node = audioContext.createBufferSource();
      node.buffer = buf;
      var nch = buf.numberOfChannels;
      if (spec && spec.length === nch) {
        var splitter = audioContext.createChannelSplitter(nch);
        node.connect(splitter);
        for (var c = 0; c < nch; c++) {
          var ratios = stereoPanRatios(spec[c].pan);
          var v = volRatio(spec[c].vol);
          var gl = audioContext.createGain();
          gl.gain.value = ratios.l * v;
          var gr = audioContext.createGain();
          gr.gain.value = ratios.r * v;
          splitter.connect(gl, c);
          gl.connect(merger, 0, 0);
          splitter.connect(gr, c);
          gr.connect(merger, 0, 1);
        }
      } else {
        // Unexpected channel count (e.g. the browser downmixed a multichannel
        // decode): connect straight to the destination so it still plays.
        node.connect(audioContext.destination);
      }
      sources.push(node);
    }

    self.stop = function(){
      sources.forEach(function(node){
        try { node.stop(); } catch (e) { /* already stopped */ }
      });
    };

    // Start every source at the same context time so the stems stay
    // sample-synchronized; each begins at offset t within its own buffer.
    var when = audioContext.currentTime;
    sources.forEach(function(node){ node.start(when, t); });
    cb();
  };
}

// Decode an Ogg Vorbis file (ArrayBuffer) into an AudioBuffer via the bundled
// WASM decoder, returning a Promise<AudioBuffer>. This exists because the host's
// NATIVE decoder can't always handle MULTICHANNEL Ogg Vorbis: notably Electron's
// bundled ffmpeg fails to decode the 9–14 channel streams a Rock Band mogg
// demuxes to (both decodeAudioData and <audio> reject them), while desktop
// Chrome's ffmpeg accepts them. The WASM decoder (libvorbis) decodes any channel
// count, so we decode to raw per-channel PCM and build the AudioBuffer ourselves,
// then mix per-channel exactly as before. Falls back to the platform decoder when
// the WASM lib isn't present (e.g. a standalone embedded build), which is fine
// for the stereo content that path serves.
function decodeOggVorbis(audioContext, arrayBuffer){
  var pkg = window['ogg-vorbis-decoder'];
  var Decoder = pkg && pkg.OggVorbisDecoder;
  if (!Decoder) {
    return audioContext.decodeAudioData(arrayBuffer.slice(0));
  }
  var decoder = new Decoder();
  return decoder.ready.then(function(){
    return decoder.decode(new Uint8Array(arrayBuffer));
  }).then(function(result){
    try { decoder.free(); } catch (e) { /* already freed */ }
    var channels = result.channelData;
    var frames = result.samplesDecoded;
    if (!channels || !channels.length || !frames) {
      throw new Error('empty vorbis decode');
    }
    var buffer = audioContext.createBuffer(channels.length, frames, result.sampleRate);
    for (var c = 0; c < channels.length; c++) {
      // The decoder may pad the channel arrays past samplesDecoded; copy only
      // the valid frames so the AudioBuffer length matches the real audio.
      buffer.copyToChannel(channels[c].subarray(0, frames), c);
    }
    return buffer;
  });
}

// Build a MultiTrackAudio from window.onyxAudio (external manifest) when
// present, otherwise from window.audioBin (the embedded base64 stereo file).
// The embedded file is already a pre-mixed stereo render, so it maps to a
// single source whose two channels are hard-panned L/R at unity gain — the
// identity case of the mix above.
exports.loadAudio = function(cb){
  return function(){
    var AudioContext = window.AudioContext // Default
      || window.webkitAudioContext // Safari and old versions of Chrome
      || false;
    var audioContext = new AudioContext();

    if (window.onyxAudio && window.onyxAudio.sources) {
      var manifest = window.onyxAudio.sources;
      var decoded = new Array(manifest.length);
      var remaining = manifest.length;

      var finish = function(){
        // Compact successes, keeping each buffer paired with its spec.
        var buffers = [];
        var specs = [];
        for (var i = 0; i < manifest.length; i++) {
          if (decoded[i]) {
            buffers.push(decoded[i]);
            specs.push(manifest[i].channels);
          }
        }
        cb(new MultiTrackAudio(audioContext, buffers, specs))();
      };

      if (remaining === 0) { finish(); return; }

      var settle = function(){ if (--remaining === 0) finish(); };
      manifest.forEach(function(source, i){
        fetch(source.url).then(function(resp){
          return resp.arrayBuffer();
        }).then(function(arrayBuffer){
          return decodeOggVorbis(audioContext, arrayBuffer);
        }).then(function(audioBuffer){
          decoded[i] = audioBuffer;
          settle();
        }).catch(function(){
          settle(); // one source failed to load or decode — mix the rest
        });
      });
    } else {
      var u8array = b64.toByteArray(window.audioBin);
      // note: can't use the promise version because Safari
      audioContext.decodeAudioData(u8array.buffer, function(audioBuffer){
        cb(new MultiTrackAudio(
          audioContext,
          [audioBuffer],
          [[{ pan: -1, vol: 0 }, { pan: 1, vol: 0 }]]
        ))();
      }, function(){
        // audio loading failed
      });
    }
  };
};

exports.playFrom = function(audio){
  return function(t){
    return function(cb){
      return function(){
        audio.playFrom(t, cb);
      };
    };
  };
};

exports.stop = function(audio){
  return function(){
    audio.stop();
  };
};
