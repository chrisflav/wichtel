// The page's words: both languages say everything, and every explanation the server can give
// has a German rendering.
"use strict";
const test = require("node:test");
const assert = require("node:assert");
const I18N = require("../static/i18n.js");

test("German and English have the same keys", () => {
  assert.deepStrictEqual(Object.keys(I18N.strings.de).sort(), Object.keys(I18N.strings.en).sort());
});

test("every issue kind has a German explanation", () => {
  const kinds = ["too_few", "require_twice", "require_shared", "require_self", "require_forbidden",
    "no_receiver", "no_giver", "crowded", "short_circle", "mutual_required", "two_mutual",
    "no_assignment", "gave_up", "out_of_time"];
  for (const kind of kinds) {
    const text = I18N.explain("de", { kind, message: "ENGLISH", people: ["Anna", "Ben", "Clara"],
      receivers: ["Dora"], rules: [{ index: 2, line: 3 }], count: 5 });
    assert.notStrictEqual(text, "ENGLISH", kind);
    assert.ok(!text.includes("undefined"), `${kind}: ${text}`);
  }
});

test("an explanation names the people and the rules", () => {
  const text = I18N.explain("de", { kind: "no_receiver", people: ["Alice"],
    rules: [{ index: 2, line: 2 }, { index: 4, line: 7 }] });
  assert.strictEqual(text, "Alice kann niemanden beschenken: alle sind ausgeschlossen durch Regel 2 (Zeile 2) und Regel 4 (Zeile 7).");
});

test("English uses the server's message", () => {
  assert.strictEqual(I18N.explain("en", { kind: "no_receiver", message: "from the server" }), "from the server");
});

test("lists read naturally", () => {
  assert.strictEqual(I18N.andList("de", ["a", "b", "c"]), "a, b und c");
  assert.strictEqual(I18N.andList("en", ["a", "b"]), "a and b");
  assert.strictEqual(I18N.andList("en", ["a"]), "a");
});
