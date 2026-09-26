"use strict";

// module Main

exports.onyxSong = window.onyxSong;

exports.onPoint = function(onclick) {
  return function() {
    var touched = false;
    window.addEventListener("touchstart", function(e) {
      touched = true;
      var touch = e.touches[0];
      onclick({x: touch.clientX, y: touch.clientY})();
      e.stopPropagation();
      e.preventDefault();
    });
    window.addEventListener("click", function(e) {
      if (touched) return;
      onclick({x: e.clientX, y: e.clientY})();
    });
  };
};

exports.onKey = function(onkey) {
  return function() {
    window.addEventListener("keydown", function(e) {
      var t = e.target;
      // don't hijack keys while the user is interacting with a menu control
      if (t && (t.tagName === "INPUT" || t.tagName === "TEXTAREA" || t.isContentEditable)) {
        return;
      }
      var key = (e.key === "Spacebar") ? " " : e.key; // normalize legacy name
      if (key === " ") {
        e.preventDefault(); // stop the page from scrolling on spacebar
      }
      onkey(key)();
    });
  };
};

exports.displayError = function(err) {
  return function() {
    document.getElementById('the-error-message').innerHTML = err;
    document.getElementById('the-canvas').style.display = 'none';
  };
};

exports.setTitle = function(str) {
  return function() {
    document.title = str;
  };
};

exports.openMenu = function() {
  document.getElementById('the-side-menu').classList.add('menu-open');
};

exports.closeMenu = function() {
  document.getElementById('the-side-menu').classList.remove('menu-open');
};

var menuImmutable = null;
var menuMutable = null;
var mobileCharts = [];
var mobileSelection = null;

function isNarrowScreen() {
  return window.matchMedia('(max-width: 700px)').matches;
}

function chartKey(part, fpart) {
  return JSON.stringify([part.partName, fpart.typeName]);
}

function selectedMobileChart() {
  var selected = mobileCharts.filter(function(chart) { return chart.key === mobileSelection; })[0];
  return selected || mobileCharts.filter(function(chart) {
    return chart.fpart.difficulties.some(function(diff) { return diff.enabled; });
  })[0] || mobileCharts[0];
}

function updateMobileButtons() {
  var selected = selectedMobileChart();
  if (!selected) return;
  mobileSelection = selected.key;
  mobileCharts.forEach(function(chart) {
    chart.button.setAttribute('aria-pressed', chart.key === selected.key ? 'true' : 'false');
  });
}

// https://stackoverflow.com/a/122190 by ConroyP
function clone(obj) {
  if (obj === null || typeof (obj) !== 'object' || 'isActiveClone' in obj)
    return obj;

  if (obj instanceof Date)
    var temp = new obj.constructor(); //or new Date(obj);
  else
    var temp = obj.constructor();

  for (var key in obj) {
    if (Object.prototype.hasOwnProperty.call(obj, key)) {
      obj['isActiveClone'] = null;
      temp[key] = clone(obj[key]);
      delete obj['isActiveClone'];
    }
  }
  return temp;
}

// --- Settings <-> URL persistence ---------------------------------------
// The current menu state is serialized into a `settings` parameter in the URL
// so that reopening the same link restores the chosen toggles and the set of
// visible instruments. Visible difficulties are keyed by name
// ([partName, typeName, diffName]) so a link stays valid across regenerations
// of the same song. JSON-stringified triples are used as map keys, which is
// collision-proof regardless of what characters the names contain.

function diffKey(partName, typeName, diffName) {
  return JSON.stringify([partName, typeName, diffName]);
}

function serializeMenu() {
  var visible = [];
  menuMutable.parts.forEach(function(part) {
    part.flexParts.forEach(function(fpart) {
      fpart.difficulties.forEach(function(diff) {
        if (diff.enabled) visible.push([part.partName, fpart.typeName, diff.diffName]);
      });
    });
  });
  return {
    a: menuMutable.autoplay        ? 1 : 0,
    t: menuMutable.autostart       ? 1 : 0,
    l: menuMutable.leftyFlip       ? 1 : 0,
    s: menuMutable.staticVert      ? 1 : 0,
    b: menuMutable.blackBackground ? 1 : 0,
    p: menuMutable.preview3D       ? 1 : 0,
    m: mobileSelection,
    v: visible
  };
}

function applyMenuSettings(state) {
  if (!state) return;
  if ('a' in state) menuMutable.autoplay        = !!state.a;
  if ('t' in state) menuMutable.autostart       = !!state.t;
  if ('l' in state) menuMutable.leftyFlip       = !!state.l;
  if ('s' in state) menuMutable.staticVert      = !!state.s;
  if ('b' in state) menuMutable.blackBackground = !!state.b;
  if ('p' in state) menuMutable.preview3D       = !!state.p;
  if (typeof state.m === 'string') mobileSelection = state.m;
  if (Array.isArray(state.v)) {
    var enabled = {};
    state.v.forEach(function(k) {
      if (Array.isArray(k)) enabled[diffKey(k[0], k[1], k[2])] = true;
    });
    menuMutable.parts.forEach(function(part) {
      part.flexParts.forEach(function(fpart) {
        fpart.difficulties.forEach(function(diff) {
          diff.enabled = !!enabled[diffKey(part.partName, fpart.typeName, diff.diffName)];
        });
      });
    });
  }
}

function readUrlSettings() {
  try {
    var raw = new URLSearchParams(window.location.search).get('settings');
    if (!raw && window.location.hash) {
      raw = new URLSearchParams(window.location.hash.replace(/^#/, '')).get('settings');
    }
    return raw ? JSON.parse(raw) : null;
  } catch (e) {
    return null;
  }
}

function writeUrlSettings() {
  var json = JSON.stringify(serializeMenu());
  try {
    var qs = new URLSearchParams(window.location.search);
    qs.set('settings', json);
    var newUrl = window.location.pathname + '?' + qs.toString() + window.location.hash;
    window.history.replaceState(null, '', newUrl);
  } catch (e) {
    // file:// and some sandboxes reject replaceState on the path; fall back to
    // the hash fragment, which is always same-document.
    try {
      window.location.hash = 'settings=' + encodeURIComponent(json);
    } catch (e2) { /* give up silently */ }
  }
}

exports.fillMenu = function(song) {
  return function(settings) {
    return function() {
      menuMutable = clone(settings);
      // restore any settings saved in the URL before building the controls
      applyMenuSettings(readUrlSettings());
      menuImmutable = clone(menuMutable);
      var mobileNav = document.getElementById('mobile-instruments');
      mobileCharts = [];
      menuMutable.parts.forEach(function(part, partIndex) {
        part.flexParts.forEach(function(fpart, flexIndex) {
          if (!fpart.difficulties.length) return;
          var button = document.createElement('button');
          var img = document.createElement('img');
          var chart = {
            key: chartKey(part, fpart),
            partIndex: partIndex,
            flexIndex: flexIndex,
            fpart: fpart,
            button: button
          };
          button.type = 'button';
          button.setAttribute('aria-label', part.partName + ' ' + fpart.typeName);
          img.src = fpart.typeIconURL;
          img.alt = '';
          button.appendChild(img);
          button.addEventListener('click', function(e) {
            e.stopPropagation();
            mobileSelection = chart.key;
            updateMobileButtons();
            writeUrlSettings();
          });
          mobileNav.appendChild(button);
          mobileCharts.push(chart);
        });
      });
      // The canvas's global touch handler interprets taps as timeline/menu
      // input. Keep instrument taps on the overlay while preserving click.
      mobileNav.addEventListener('touchstart', function(e) { e.stopPropagation(); });
      mobileNav.addEventListener('click', function(e) { e.stopPropagation(); });
      updateMobileButtons();
      function tag(p,t,f){
        var element = document.createElement(t);
        if (f) f(element);
        p.appendChild(element);
      }
      var menu = document.getElementById('the-side-menu');
      tag(menu, 'h1', function(h1){
        h1.innerHTML = song.title;
      });
      tag(menu, 'h2', function(h2){
        h2.innerHTML = song.artist;
      });
      if (song.author.match(/\S/)) {
        tag(menu, 'h4', function(h4){
          h4.innerHTML = 'Author: ' + song.author;
        });
      }
      tag(menu, 'div', function(divSwitches){
        divSwitches.className = 'switches';
        function settingsToggle(key, name) {
          tag(divSwitches, 'p', function(p){
            tag(p, 'label', function(label){
              tag(label, 'input', function(checkbox){
                checkbox.type = 'checkbox';
                checkbox.checked = menuMutable[key];
                checkbox.addEventListener('change', function(e){
                  menuMutable[key] = e.target.checked;
                  menuImmutable = clone(menuMutable);
                  writeUrlSettings();
                });
              });
              label.insertAdjacentHTML('beforeend', ' ' + name);
            });
          });
        }
        settingsToggle('preview3D', '3D View');
        settingsToggle('autostart', 'Autoplay');
        settingsToggle('autoplay', 'Enable Bots');
        settingsToggle('leftyFlip', 'Lefty Flip');
        settingsToggle('staticVert', 'Static Instruments');
        settingsToggle('blackBackground', 'Black Background');
      });
      function setIcon(part, fpart, img) {
        img.src = fpart.typeIconURL;
        img.alt = fpart.typeName;
        img.title = fpart.typeName;
      }
      menuMutable.parts.forEach(function(part){
        tag(menu, 'div', function(div){
          tag(div, 'h3', function(h3){
            h3.innerHTML = part.partName;
          });
          tag(div, 'form', function(form){
            part.flexParts.forEach(function(fpart){
              tag(form, 'p', function(p){
                tag(p, 'img', function(img){
                  img.className = 'instrument-icon';
                  setIcon(part, fpart, img);
                });
                fpart.difficulties.forEach(function(diff){
                  tag(p, 'label', function(label){
                    tag(label, 'input', function(checkbox){
                      checkbox.type = 'checkbox';
                      checkbox.checked = diff.enabled;
                      checkbox.addEventListener('change', function(e){
                        diff.enabled = e.target.checked;
                        menuImmutable = clone(menuMutable);
                        writeUrlSettings();
                      });
                    });
                    label.insertAdjacentHTML('beforeend', ' ' + diff.diffName);
                  });
                });
              });
            });
          });
        });
      });
      tag(menu, 'p', function(p){
        p.className = 'onyx-link';
        p.innerHTML = '<a target="_blank" href="https://github.com/mtolly/onyx">Onyx Music Game Toolkit</a>';
      });
      menu.addEventListener('click', function(e){ e.stopPropagation(); });
      menu.addEventListener('touchstart', function(e){ e.stopPropagation(); });
    };
  };
};

exports.readMenu = function() {
  if (isNarrowScreen() && mobileCharts.length) {
    var selected = selectedMobileChart();
    // Keep desktop's checked difficulties untouched. The narrow layout draws
    // exactly one difficulty of the selected chart, even after a resize.
    return Object.assign({}, menuImmutable, {
      parts: menuImmutable.parts.map(function(part, partIndex) {
        return Object.assign({}, part, {
          flexParts: part.flexParts.map(function(fpart, flexIndex) {
            var active = partIndex === selected.partIndex && flexIndex === selected.flexIndex;
            var difficulty = fpart.difficulties.findIndex(function(diff) { return diff.enabled; });
            if (difficulty < 0) difficulty = 0;
            return Object.assign({}, fpart, {
              difficulties: fpart.difficulties.map(function(diff, index) {
                return Object.assign({}, diff, { enabled: active && index === difficulty });
              })
            });
          })
        });
      })
    });
  }
  return menuImmutable;
};

exports.performanceNow = function() {
  return performance.now();
};
