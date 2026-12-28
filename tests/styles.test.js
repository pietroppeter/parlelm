// The styles of static/styles.js, and that they agree with the Elm and CSS sides
const test = require("node:test");
const assert = require("node:assert");
const fs = require("node:fs");
const path = require("node:path");
const Stili = require("../static/styles.js");

const read = (file) => fs.readFileSync(path.join(__dirname, "..", file), "utf8");
const only = ({ light, dark, look }) => ({ light, dark, look });

test("every ready-made style has a short address and comes back the same", () => {
  for (const style of Stili.STYLES) {
    assert.equal(Stili.toQuery(style, true), `stile=${style.id}&tema=scuro`);
    assert.deepEqual(Stili.fromQuery(`?stile=${style.id}`), only(style));
  }
});

test("a changed style comes back the same", () => {
  const style = Stili.clone(only(Stili.byId("munari")));
  const other = Stili.byId("hokusai");
  style.light = Stili.clone(other.light);
  style.dark = { ...other.dark, ink: "#abcdef" };
  Object.assign(style.look, { font: "Bodoni Moda", lower: true, gap: 0, tileTex: "pois", win: "battito", speed: 50 });
  style.look.shapes.missing = "esagono";
  const query = Stili.toQuery(style);
  assert.match(query, /colori=hokusai/);
  assert.match(query, /scuro\.ink=abcdef/);
  assert.deepEqual(Stili.fromQuery("?" + query), style);
});

test("no style in the address means the default one", () => {
  for (const query of ["", "?", "?utm_source=x", "?stile=nessuno", "?tema=scuro", "?chiaro.ink=red", "?forma.exact=constructor"])
    assert.equal(Stili.fromQuery(query), null, query);
});

test("wrong values are ignored and numbers stay within their limits", () => {
  const { light, look } = Stili.fromQuery("?stile=bruna&chiaro.exact=url(x)&font=Comic&spazio=999&peso=abc&angoli=-3");
  assert.equal(light.exact, Stili.byId("bruna").light.exact);
  assert.equal(look.font, "Fredoka");
  assert.equal(look.weight, 600);
  assert.equal(look.gap, 12);
  assert.equal(look.round, 0);
});

test("the default style is the same in Elm", () => {
  const elm = read("src/Theme.elm");
  for (const mode of ["light", "dark"]) {
    const block = elm.slice(elm.indexOf(`\n${mode} =`), elm.indexOf("look = defaultLook", elm.indexOf(`\n${mode} =`)));
    const { colors } = Stili.forElm(Stili.byId("oggi"))[mode];
    for (const key of Stili.KEYS.filter((k) => k !== "texture"))
      assert.ok(block.includes(` ${key} = rgb255 ${colors[key].join(" ")}\n`), `${mode} ${key}`);
  }
});

test("every animation and font exists", () => {
  const css = read("static/animations.css");
  for (const [prefix, names] of [["reveal", Stili.REVEAL], ["typing", Stili.TYPING], ["win", Stili.WIN]])
    for (const name in names) if (name !== "nessuna") assert.ok(css.includes(`.${prefix}-${name}`), `${prefix}-${name}`);
  for (const name in Stili.REFUSE) if (name !== "nessuna") for (const v of "ab") assert.ok(css.includes(`.refuse-${name}-${v} `));
  for (const [texture, name] of Object.entries(Stili.MOTION)) {
    assert.ok(Stili.TEX[texture], texture);
    assert.ok(css.includes(`.moto-${name} `), name);
  }
  const fonts = read("static/fonts.css");
  for (const font in Stili.FONTS) assert.ok(fonts.includes(`"${font}"`), font);
  for (const [, file] of fonts.matchAll(/url\("(.*?)"\)/g)) assert.ok(fs.existsSync(path.join(__dirname, "../static", file)), file);
});

test("the shared result: three emoji and a link that may keep the style", () => {
  for (const style of Stili.STYLES) assert.equal(Stili.emojiOf(style.look.emoji).join(""), style.look.emoji, style.id);
  const style = Stili.fromQuery("?stile=carle&emoji=❤️👍🏽🇮🇹&link=no");
  assert.deepEqual(Stili.forElm(style).sharing, { emoji: ["❤️", "👍🏽", "🇮🇹"], hasLink: false });
  assert.deepEqual(Stili.fromQuery("?" + Stili.toQuery(style)), style);
  assert.equal(Stili.fromQuery("?stile=carle&emoji=hokusai").look.emoji, Stili.byId("hokusai").look.emoji);
  assert.equal(Stili.toQuery(Stili.fromQuery("?link=stile")), "stile=oggi&link=stile");
  for (const wrong of ["abc", "🔴🔴⚫", "🔴⚫", "🔴🟡⚫🟣", ""]) assert.equal(Stili.fromQuery("?emoji=" + wrong), null, wrong);
  const [exact, present, missing] = Stili.emojiOf(Stili.byId("oggi").look.emoji);
  assert.ok(read("src/Sharing.elm").includes(`{ exact = "${exact}", present = "${present}", missing = "${missing}", hasLink = True }`));
});

test("the background moves only if asked, and only with a pattern that can", () => {
  const motion = (query) => Stili.forElm(Stili.fromQuery(query)).look.pageMotion;
  assert.equal(motion("?stile=natale"), "cade");
  assert.equal(motion("?stile=natale&sfondo.animato=0"), "");
  assert.equal(motion("?stile=hokusai"), "");
  assert.equal(motion("?stile=hokusai&sfondo.animato=1"), "onda");
  assert.equal(motion("?stile=pasqua&sfondo.animato=1"), "");
});

test("the messages at the end of a game", () => {
  const style = Stili.fromQuery("?stile=carle&fine.1=Magia!&fine.persa=  Peccato,%0A PAROLA &fine.2=&fine.7=x&fine.3=" + "a".repeat(99));
  assert.deepEqual(style.look.ends, { 1: "Magia!", persa: "Peccato, PAROLA", 3: "a".repeat(Stili.END_LENGTH) });
  assert.deepEqual(Stili.fromQuery("?" + Stili.toQuery(style)), style);
  const { won, lost } = Stili.forElm(style).messages;
  assert.deepEqual([won.length, won[0], won[1], lost], [6, "Magia!", Stili.ENDS[2], "Peccato, PAROLA"]);
  assert.equal(Stili.fromQuery("?fine.2="), null);
  const elm = read("src/Messages.elm");
  for (const text of Object.values(Stili.ENDS)) assert.ok(elm.includes(`"${text}"`), text);
});

test("letters can be read on every color", () => {
  const luminance = (hex) => {
    const [r, g, b] = [1, 3, 5].map((i) => parseInt(hex.substr(i, 2), 16) / 255).map((v) => (v <= 0.03928 ? v / 12.92 : ((v + 0.055) / 1.055) ** 2.4));
    return 0.2126 * r + 0.7152 * g + 0.0722 * b;
  };
  const contrast = (a, b) => (Math.max(luminance(a), luminance(b)) + 0.05) / (Math.min(luminance(a), luminance(b)) + 0.05);
  const pairs = [["ink", "background"], ["ink", "surface"], ["ink", "typed"], ["ink", "key"], ["muted", "background"], ["accent", "background"],
    ["accentInk", "accent"], ["exactInk", "exact"], ["presentInk", "present"], ["missingInk", "missing"]];
  for (const style of Stili.STYLES) for (const mode of ["light", "dark"]) for (const [a, b] of pairs)
    assert.ok(contrast(style[mode][a], style[mode][b]) >= 4.5, `${style.id} ${mode}: ${a} on ${b}`);
});
