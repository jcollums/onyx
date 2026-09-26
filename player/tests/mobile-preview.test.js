"use strict";

const assert = require("node:assert/strict");
const test = require("node:test");

class Element {
  constructor() {
    this.children = [];
    this.listeners = {};
    this.attributes = {};
  }

  appendChild(child) {
    this.children.push(child);
  }

  addEventListener(name, callback) {
    this.listeners[name] = callback;
  }

  setAttribute(name, value) {
    this.attributes[name] = value;
  }

  getAttribute(name) {
    return this.attributes[name];
  }

  insertAdjacentHTML() {}

  dispatch(name) {
    this.listeners[name]({ stopPropagation() {} });
  }
}

test("mobile shows one selectable chart without changing desktop visibility", () => {
  const nav = new Element();
  const menu = new Element();
  let narrow = true;
  let writtenUrl = "";
  global.window = {
    onyxSong: {},
    matchMedia: () => ({ matches: narrow }),
    location: { search: "", hash: "", pathname: "/preview/index.html" },
    history: { replaceState: (_state, _title, url) => { writtenUrl = url; } }
  };
  global.document = {
    getElementById: (id) => id === "mobile-instruments" ? nav : menu,
    createElement: () => new Element()
  };

  const player = require("../src/Main.js");
  const settings = {
    parts: [
      { partName: "guitar", flexParts: [
        { typeName: "5-Fret", typeIconURL: "guitar.png", difficulties: [
          { diffName: "Expert", enabled: true },
          { diffName: "Hard", enabled: true }
        ] }
      ] },
      { partName: "bass", flexParts: [
        { typeName: "5-Fret", typeIconURL: "bass.png", difficulties: [
          { diffName: "Expert", enabled: true }
        ] }
      ] }
    ],
    autoplay: true, autostart: false, leftyFlip: false,
    staticVert: false, blackBackground: false, preview3D: true
  };
  player.fillMenu({ title: "Song", artist: "Artist", author: "" })(settings)();

  assert.equal(nav.children.length, 2);
  assert.equal(nav.children[0].getAttribute("aria-pressed"), "true");
  assert.deepEqual(player.readMenu().parts.flatMap(part =>
    part.flexParts.flatMap(chart => chart.difficulties.map(diff => diff.enabled))
  ), [true, false, false]);

  nav.children[1].dispatch("click");
  assert.equal(nav.children[1].getAttribute("aria-pressed"), "true");
  assert.deepEqual(player.readMenu().parts.flatMap(part =>
    part.flexParts.flatMap(chart => chart.difficulties.map(diff => diff.enabled))
  ), [false, false, true]);
  assert.equal(JSON.parse(new URL(writtenUrl, "https://example.test").searchParams.get("settings")).m,
    '["bass","5-Fret"]');

  narrow = false;
  assert.deepEqual(player.readMenu().parts.flatMap(part =>
    part.flexParts.flatMap(chart => chart.difficulties.map(diff => diff.enabled))
  ), [true, true, true]);
});
