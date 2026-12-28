// The styles of the game: ready-made ones, and the ones written in the address, such as
// ?stile=hokusai&forme=munari&chiaro.exact=0a7d5c (see README.md).
// Used by the game (ports.js), by the style editor (stile/) and by the tests.
var Stili = (function () {
// I colori di uno stile, nell'ordine in cui sono scritti nelle tavolozze qui sotto
const KEYS = ["background","surface","ink","muted","line","accent","accentInk","typed","typedLine","exact","exactInk","present","presentInk","missing","missingInk","key","edge","texture"];
const pal = s => Object.fromEntries(s.trim().split(/\s+/).map((h, i) => [KEYS[i], "#" + h.toLowerCase()]));

const FONTS = {
  "Bricolage Grotesque": "sans-serif", "Jost": "sans-serif", "Unbounded": "sans-serif", "Grandstander": "cursive",
  "Young Serif": "serif", "Fredoka": "sans-serif", "Caveat Brush": "cursive", "Shippori Mincho": "serif",
  "Dela Gothic One": "sans-serif", "Zen Kaku Gothic New": "sans-serif", "Kiwi Maru": "serif",
  "DM Mono": "monospace", "Bodoni Moda": "serif", "Baloo 2": "sans-serif", "Space Grotesk": "sans-serif"
};

const WIDE = ["Unbounded", "Dela Gothic One"]; // caratteri larghi: le parole intere vanno più piccole

const look = (shapes, font, weight, o) => Object.assign({
  shapes: Object.fromEntries(["exact","present","missing","typed","key"].map((k, i) => [k, shapes.split(" ")[i]])),
  font, weight, letter: 54, lower: false, gap: 6, border: 2, outline: 0, round: 24,
  bgTex: "nessuna", bgAlpha: 40, bgSize: 28, bgMove: false, tileTex: "nessuna", tileAlpha: 25, tileSize: 14,
  reveal: "gira", typing: "pop", refuse: "scuoti", win: "nessuna", speed: 100, link: "si", ends: {}
}, o);

const STYLES = [
  { id: "oggi", name: "Parlelm oggi", who: "Il gioco com’è adesso", story: "Viola, rosa e giallo su crema: il punto di partenza.",
    light: pal("fffbe8 fffffa 2b1829 735a6f f0c8e8 800080 fffbe8 ffd6f9 ff8eec 800080 fffbe8 ffdf00 2b1829 584355 fffbe8 ffcdf7 2b1829 f0c8e8"),
    dark: pal("1d121e 2b1c2c fff3de c4aabf 563c54 ffaff3 2b1829 4a2d49 ffaff3 a82cbe fffbe8 ffdf00 2b1829 3a2d3a b29eae 70486d fff3de 563c54"),
    look: look("disco foglia mattonella morbido morbido", "Bricolage Grotesque", 700, { emoji: "🟣🟡⚫" }) },
  { id: "munari", name: "Munari in primavera", who: "Bruno Munari, designer", story: "Cerchio, triangolo e quadrato nella tavolozza Haru di tabelline: susino, nontiscordardimé, colza e inchiostro.",
    light: pal("fcfaf2 fffffb 1c1c1c 66645e d9d5c6 b83a62 fffffb e4f1f9 7db9de e16b8c 1c1c1c f7d94c 1c1c1c 1c1c1c fcfaf2 cfe5f3 1c1c1c 7db9de"),
    dark: pal("1c1c1c 2a2a29 fcfaf2 b5b2a6 4a4944 f08fab 1c1c1c 2b4252 7db9de e16b8c 1c1c1c f7d94c 1c1c1c 5a5955 fcfaf2 35566b fcfaf2 7db9de"),
    look: look("disco triangolo quadrato quadrato quadrato", "Jost", 700, { emoji: "🌸🔶⬛", reveal: "volta", typing: "pop", refuse: "inclina", win: "giravolta", speed: 100, round: 0, gap: 8 }) },
  { id: "sottsass", name: "Laminato Memphis", who: "Ettore Sottsass, designer", story: "Scalini, archi e ghirigori neri come i laminati degli anni Ottanta.",
    light: pal("f6f3ec ffffff 111111 595650 111111 cc1f5a ffffff fff1ad 111111 35bfb0 111111 ff9fc2 111111 111111 ffffff ffe066 111111 111111"),
    dark: pal("17151c 26232d ffffff bcb6c6 6d6678 ff7fae 17151c 4d4420 ffe066 35bfb0 111111 ff9fc2 111111 4b4656 ffffff 5e4a86 ffffff ffffff"),
    look: look("scalini arco quadrato quadrato quadrato", "Unbounded", 700, { emoji: "🟩🎀⬛", reveal: "timbro", typing: "molla", refuse: "gelatina", win: "salto", speed: 100, letter: 46, outline: 2, round: 4, bgTex: "ghirigori", bgAlpha: 14, bgSize: 44, tileTex: "ghirigori", tileAlpha: 22, tileSize: 26 }) },
  { id: "carle", name: "Il bruco affamato", who: "Eric Carle, illustratore", story: "Carta velina dipinta a mano: una mela morsicata, una foglia e la terra.",
    light: pal("fffdf4 ffffff 2a2118 6d5c4a e5dcc0 cf241b ffffff ffedb5 f0a51e 2f7d27 ffffff f59a23 2a2118 6b3f2a ffffff cfe3a1 2a2118 e8c35a"),
    dark: pal("15231a 20342a fff7df b3c2a4 3d5a45 ff8a73 2a1210 4d4a1e f0c23a 36802d ffffff f59a23 2a2118 5b4335 ecdcc8 3c6340 fff7df 6f9a4f"),
    look: look("morso foglia ritaglio ritaglio ritaglio", "Grandstander", 800, { emoji: "🍏🍂🟤", reveal: "morso", typing: "molla", refuse: "scuoti", win: "onda", speed: 90, gap: 7, round: 24, tileTex: "pennellate", tileAlpha: 22, tileSize: 10 }) },
  { id: "lionni", name: "Piccolo blu, piccolo giallo", who: "Leo Lionni, autore e illustratore", story: "Carta strappata: quando il blu e il giallo si abbracciano, la lettera giusta diventa verde.",
    light: pal("f7f2e6 fffdf6 22313f 64696b ddd5c0 2460a7 ffffff cfe2f3 2f6db5 26794a ffffff f5c518 22313f 6e6a5e ffffff bcd6ee 22313f c9bfa5"),
    dark: pal("17222d 223140 f7f2e6 aebac4 40566a 8fbdf0 17222d 27476b 6ea6e6 2f8552 ffffff f5c518 22313f 4c5258 e6e2d8 335a85 f7f2e6 40566a"),
    look: look("strappo strappo2 sasso strappo3 sasso", "Young Serif", 400, { emoji: "🟢🟡⚫", reveal: "sfuma", typing: "cade", refuse: "inclina", win: "battito", speed: 85, gap: 7, round: 14, bgTex: "carta", bgAlpha: 90, bgSize: 60 }) },
  { id: "bruna", name: "Contorno nero", who: "Dick Bruna, illustratore", story: "Pochi colori pieni, una linea nera spessa e nient’altro.",
    light: pal("ffcc00 ffffff 111111 4d3f00 111111 0050a0 ffffff ffffff 111111 d4330e ffffff 0057a8 ffffff 111111 ffffff ffffff 111111 111111"),
    dark: pal("0b3a73 0f4a92 ffffff c3d6ee 05203f ffcc00 111111 1a62b8 ffffff d4330e ffffff ffcc00 111111 0a1a2e ffffff 2370c9 05101f 05203f"),
    look: look("disco morbido quadrato morbido morbido", "Fredoka", 600, { emoji: "🔴🟦⬛", reveal: "salto", typing: "pop", refuse: "scuoti", win: "salto", speed: 110, letter: 58, border: 4, outline: 4, round: 18, gap: 7 }) },
  { id: "matisse", name: "Forbici e colore", who: "Henri Matisse, artista", story: "Alghe, fiori e sassi tagliati direttamente nella carta colorata.",
    light: pal("fff8ec ffffff 1b1b33 6a5f63 f2cdb0 c9124f ffffff ffe3c8 e8572a 1f3fa8 ffffff f2a900 1b1b33 1b1b1b fff8ec f9bccb 1b1b33 f2a900"),
    dark: pal("14205a 1d2c74 fff8ec b9c1e6 4050a0 ff9db8 14205a 45338a f2a900 e8572a 14143a f2c230 1b1b33 0b1136 dfe3f8 3c55b8 fff8ec ff7a9a"),
    look: look("alga fiore ritaglio ritaglio sasso", "Caveat Brush", 400, { emoji: "🔵🌼⬛", reveal: "taglio", typing: "cade", refuse: "inclina", win: "giravolta", speed: 95, letter: 64, gap: 5, round: 20, bgTex: "ritagli", bgAlpha: 40, bgSize: 90 }) },
  { id: "hokusai", name: "La grande onda", who: "Katsushika Hokusai, artista", story: "Una sola vasca di indaco, dal più profondo al più pallido, e un sole rosso.",
    light: pal("f5eeda fffcf2 0f2540 56626b cfc7ae 0b4a78 ffffff dff1f2 4f9fb5 006284 ffffff b9432b ffffff 566c73 ffffff a5dee4 0f2540 4f9fb5"),
    dark: pal("0f2540 17345a f5eeda a9bccb 33527a a5dee4 0f2540 1d4b6b a5dee4 08789d ffffff e0694c 0f1a2c 36485c dce4ea 2a5f86 f5eeda a5dee4"),
    look: look("onda disco quadrato quadrato morbido", "Shippori Mincho", 800, { emoji: "🌊🔴⬛", reveal: "marea", typing: "cade", refuse: "gelatina", win: "onda", speed: 80, round: 6, bgTex: "seigaiha", bgAlpha: 30, bgSize: 36, tileTex: "nessuna" }) },
  { id: "kusama", name: "Zucche a pois", who: "Yayoi Kusama, artista", story: "Pois all’infinito: rossi sul bianco, neri sulla zucca gialla.",
    light: pal("ffffff ffffff 141414 5c5c5c f3b9c0 cc1128 ffffff ffe3e6 e6142d cc1128 ffffff ffc800 141414 141414 ffffff fbd0d6 141414 e6142d"),
    dark: pal("111111 1f1f1f ffffff b9b9b9 4a4a4a ffc800 141414 3b3210 ffc800 d8152e ffffff ffc800 141414 3a3a3a ffffff 5c4b0c ffffff ffc800"),
    look: look("disco zucca morbido disco morbido", "Dela Gothic One", 400, { emoji: "🔴🎃⚫", reveal: "timbro", typing: "molla", refuse: "gelatina", win: "battito", speed: 120, letter: 48, round: 24, bgTex: "pois", bgAlpha: 28, bgSize: 34, tileTex: "pois", tileAlpha: 22, tileSize: 13 }) },
  { id: "tanaka", name: "Teatro di Edo", who: "Ikko Tanaka, grafico", story: "Un volto fatto di quarti di cerchio, nei colori di moda della vecchia Tokyo.",
    light: pal("f3ead6 fffbf0 1c1c1c 66604f d5c9ab 00647a ffffff dcebc4 7ba23f 77428d ffffff ffb11b 1c1c1c 3d3a36 fcfaf2 b5dde4 1c1c1c 0089a7"),
    dark: pal("241a2b 33263c fcfaf2 bdb0c6 57456a ffb11b 1c1c1c 3a4a26 a3c96a a45fbf 14091a ffb11b 1c1c1c 45404b e9e4ee 0f6478 fcfaf2 77428d"),
    look: look("quarto arco quadrato quadrato quadrato", "Zen Kaku Gothic New", 900, { emoji: "🟪🟧⬛", reveal: "sipario", typing: "pop", refuse: "scuoti", win: "onda", speed: 90, round: 0, gap: 4 }) },
  { id: "iwasaki", name: "Acquerello", who: "Chihiro Iwasaki, illustratrice", story: "Petali di ciliegio e macchie d’acqua: i contorni li mette chi guarda.",
    light: pal("fdf8f5 ffffff 3f3a4a 736b7c ecdde2 a34a6c ffffff fde8ec e7a3b6 a9506f ffffff f4d58d 3f3a4a 656d80 ffffff e1e5f5 3f3a4a f2b6c6"),
    dark: pal("272536 343147 fbf1f3 bdb5c9 50496a f5b5c8 272536 4a3a55 e7a3b6 c2688a 1c1420 f4d58d 3f3a4a 4a4f63 e4e4ee 4d5480 fbf1f3 8f7fc0"),
    look: look("ciliegio goccia sasso sasso morbido", "Kiwi Maru", 500, { emoji: "🌸💧⚫", reveal: "sfuma", typing: "sfuma", refuse: "inclina", win: "onda", speed: 65, gap: 7, round: 24, bgTex: "macchie", bgAlpha: 32, bgSize: 170, tileTex: "velatura", tileAlpha: 16, tileSize: 60 }) },
  { id: "natale", name: "Notte di Natale", who: "Le feste, con la neve", story: "Un abete per la lettera giusta, una stella per quella fuori posto e carbone per chi ha sbagliato.",
    light: pal("fdfaf3 ffffff 1f2a24 5d6a62 dccfbd b0152b ffffff fde6e3 d9485a 1a7040 ffffff f6c033 1f2a24 3d3735 ffffff f8d5d1 1f2a24 9cc6d6"),
    dark: pal("10231d 1b332b fdf8ec b3c7bc 3d5c50 f6c945 1f2a24 2b4a3e f6c945 1f8148 ffffff f6c033 1f2a24 4b4441 ffffff 8f1f30 fdf8ec 7fb0a6"),
    look: look("abete stella sasso morbido morbido", "Baloo 2", 800, { emoji: "🎄⭐⚫", reveal: "volta", typing: "cade", refuse: "gelatina", win: "campana", speed: 90, letter: 58, round: 24, bgTex: "neve", bgAlpha: 45, bgSize: 110, bgMove: true }) },
  { id: "capodanno", name: "Fuochi di mezzanotte", who: "Capodanno, con i coriandoli", story: "La lettera giusta scoppia come un fuoco d’artificio, quella fuori posto è una bollicina.",
    light: pal("fffaf0 ffffff 1d2140 5f6180 e3d8c2 b81460 ffffff fff0c4 e0a91b c2185f ffffff f5c542 1d2140 2b3060 ffffff dfe1f5 1d2140 e0a91b"),
    dark: pal("0f1230 1b1f45 fff8e6 b9bbdc 3f457d f5c542 1d2140 343a70 f5c542 cf1f69 ffffff f5c542 1d2140 4a4f78 ffffff 3a4391 fff8e6 f5c542"),
    look: look("scintilla disco quadrato morbido morbido", "Unbounded", 700, { emoji: "🎆🥂⚫", reveal: "timbro", typing: "pop", refuse: "scuoti", win: "giravolta", speed: 120, letter: 46, round: 24, bgTex: "coriandoli", bgAlpha: 35, bgSize: 110 }) },
  { id: "pasqua", name: "Caccia alle uova", who: "Pasqua, nel prato", story: "Uova dipinte tra i fiori: se la lettera non c’è, hai trovato solo un sasso.",
    light: pal("fbfaea ffffff 33402c 63705a d6dfc0 2c7a4b ffffff fdeaf2 e8a0c0 8a4bab ffffff ffd84d 33402c 6d6558 ffffff d7ecc8 33402c 9fd08a"),
    dark: pal("1c2a1e 28392a fbfaea b9c9b0 48604a ffd84d 33402c 4a3a50 e8a0c0 9a5abc ffffff ffd84d 33402c 5a564c ffffff 3c6b48 fbfaea 5f8f5c"),
    look: look("uovo fiore sasso uovo morbido", "Grandstander", 700, { emoji: "🐣🌼🟤", reveal: "salto", typing: "molla", refuse: "inclina", win: "salto", speed: 100, letter: 52, round: 24, bgTex: "prato", bgAlpha: 45, bgSize: 90, tileTex: "righe", tileAlpha: 9, tileSize: 18 }) },
  { id: "ferragosto", name: "Sotto l’ombrellone", who: "Ferragosto, in spiaggia", story: "Ombrellone per la lettera giusta, sole per quella fuori posto e un buco nell’acqua per quella che non c’è.",
    light: pal("fff4dc fffdf6 173a4a 5a6a6c e8d5ac c42a20 ffffff ffe7b0 f0a21a cf2f25 ffffff ffc22e 173a4a 2a6480 ffffff c9e8ee 173a4a f0a21a"),
    dark: pal("0d2a38 173c4e fff4dc b3cad0 35606f ffc22e 173a4a 2a4f5c ffc22e d4352a ffffff ffc22e 173a4a 3a5f72 ffffff 1f6f84 fff4dc 2f7f94"),
    look: look("ombrellone sole onda morbido morbido", "Fredoka", 600, { emoji: "⛱️☀️🌊", reveal: "marea", typing: "molla", refuse: "inclina", win: "onda", speed: 90, letter: 52, round: 24, bgTex: "righe", bgAlpha: 14, bgSize: 72 }) },
  { id: "halloween", name: "Dolcetto o scherzetto", who: "Halloween, tra le ragnatele", story: "Una zucca per la lettera giusta, un fantasma per quella che si nasconde altrove e una lapide per le altre.",
    light: pal("fbf0e2 fffaf3 2a1f33 6c5c74 e2cfc0 6b2fa0 ffffff ffe0bd ec7a1c ec7a1c 1d1424 cdb6f2 2a1f33 453b4d ffffff e6d9f2 2a1f33 8a6fa3"),
    dark: pal("17111f 251c31 fbf0e2 b9a9c6 4a3b5a ff9a3c 1d1424 4a3020 ff9a3c f08327 1d1424 cdb6f2 2a1f33 4d4457 ffffff 54307a fbf0e2 6d5487"),
    look: look("zucca fantasma arco arco morbido", "Caveat Brush", 400, { emoji: "🎃👻⚫", reveal: "sfuma", typing: "sfuma", refuse: "gelatina", win: "battito", speed: 85, letter: 62, round: 24, bgTex: "ragnatele", bgAlpha: 30, bgSize: 130 }) }
];

// FORME: angoli arrotondati (r) oppure un contorno di punti (p), sempre in un quadrato di lato 1
const polar = f => Array.from({ length: 72 }, (_, i) => { const a = i / 72 * 2 * Math.PI, r = f(a); return [.5 + r * Math.sin(a), .5 - r * Math.cos(a)]; });
const rough = (n, amp, seed) => { // un quadrato di carta tagliato o strappato a mano
  let s = seed; const rnd = () => (s = s * 16807 % 2147483647) / 2147483647, out = [];
  for (let e = 0; e < 4; e++) for (let i = 0; i < n; i++) {
    const t = .03 + .94 * i / n, d = amp * rnd();
    out.push([[t, d], [1 - d, t], [1 - t, 1 - d], [d, 1 - t]][e]);
  }
  return out;
};
const wave = Array.from({ length: 25 }, (_, i) => [i / 24, .09 + .09 * Math.cos(i / 24 * 4 * Math.PI)]);
const SHAPES = {
  disco: { l: "Disco", r: [.5,.5,.5,.5] }, foglia: { l: "Foglia", r: [.5,.1,.5,.1] }, quadrato: { l: "Quadrato", r: [.04,.04,.04,.04] }, mattonella: { l: "Mattonella", r: [.1,.1,.1,.1] },
  morbido: { l: "Morbido", r: [.2,.2,.2,.2] }, arco: { l: "Arco", r: [.5,.5,.04,.04] }, goccia: { l: "Goccia", r: [.5,.06,.5,.5] },
  quarto: { l: "Quarto", r: [.95,.02,.02,.02], dx: .06, dy: .05, s: .92 }, triangolo: { l: "Triangolo", p: [[.5,0],[1,1],[0,1]], dy: .17, s: .74 },
  scalini: { l: "Scalini", p: [[.18,0],[.82,0],[.82,.18],[1,.18],[1,.82],[.82,.82],[.82,1],[.18,1],[.18,.82],[0,.82],[0,.18],[.18,.18]] },
  abete: { l: "Abete", p: [[.5,0],[.8,.3],[.7,.3],[.92,.6],[.8,.6],[1,.9],[.6,.9],[.6,1],[.4,1],[.4,.9],[0,.9],[.2,.6],[.08,.6],[.3,.3],[.2,.3]], dy: .1, s: .72 },
  stella: { l: "Stella", p: polar(a => .41 + .1 * Math.cos(5 * a) + .02 * Math.cos(10 * a)), dy: .02, s: .8 },
  pallina: { l: "Pallina", p: [[.41,0],[.59,0],[.59,.1],...polar(a => .45).slice(6, 67).map(([x, y]) => [x, y + .05]),[.41,.1]], dy: .05, s: .92 },
  uovo: { l: "Uovo", p: Array.from({ length: 60 }, (_, i) => { const a = i / 60 * 2 * Math.PI; return [.5 + .43 * Math.sin(a) * (1 - .16 * Math.cos(a)), .5 - .5 * Math.cos(a)]; }), dy: .03 },
  scintilla: { l: "Scintilla", p: Array.from({ length: 28 }, (_, i) => { const a = i / 28 * 2 * Math.PI, r = i % 2 ? .4 : .5; return [.5 + r * Math.sin(a), .5 - r * Math.cos(a)]; }), s: .92 },
  ombrellone: { l: "Ombrellone", p: [...Array.from({ length: 25 }, (_, i) => { const a = Math.PI * (1 - i / 24); return [.5 + .5 * Math.cos(a), .76 - .74 * Math.sin(a)]; }),
    ...Array.from({ length: 41 }, (_, i) => i === 20 ? [[.55,.76],[.55,1],[.45,1],[.45,.76]] : [[1 - i / 40, .76 - .1 * Math.abs(Math.sin(i / 40 * 4 * Math.PI))]]).flat()], dy: -.04, s: .84 },
  fantasma: { l: "Fantasma", p: [...Array.from({ length: 25 }, (_, i) => { const a = Math.PI * (1 - i / 24); return [.5 + .45 * Math.cos(a), .46 - .45 * Math.sin(a)]; }), ...Array.from({ length: 31 }, (_, i) => [.95 - .9 * i / 30, .99 - .13 * Math.abs(Math.sin(i / 30 * 3 * Math.PI))])] },
  esagono: { l: "Esagono", p: [[.25,.02],[.75,.02],[1,.5],[.75,.98],[.25,.98],[0,.5]] },
  fiore: { l: "Fiore", p: polar(a => .44 + .06 * Math.cos(8 * a)) }, ciliegio: { l: "Ciliegio", p: polar(a => .36 + .15 * Math.sqrt(Math.abs(Math.cos(2.5 * a))) - .05 * Math.pow(Math.abs(Math.cos(2.5 * a)), 40)), s: .88 },
  alga: { l: "Alga", p: polar(a => .425 + .075 * Math.cos(6 * a + .5) + .02 * Math.sin(3 * a)), s: .92 },
  zucca: { l: "Zucca", p: polar(a => Math.min(.5, .455 + .035 * Math.abs(Math.sin(a)) + .02 * Math.cos(10 * a))) },
  sole: { l: "Sole", p: polar(a => .44 + .055 * Math.cos(12 * a)) }, onda: { l: "Onda", p: [...wave, [1,1], [0,1]], dy: .05 },
  morso: { l: "Mela morsa", p: polar(a => { const x = (a - .95) / .42; return .5 - (Math.abs(x) < 1 ? .15 * Math.sqrt(1 - x * x) : 0); }), dx: -.02, dy: .02 },
  ritaglio: { l: "Ritaglio", p: rough(2, .08, 41) }, strappo: { l: "Strappo", p: rough(9, .07, 7) }, strappo2: { l: "Strappo tondo", p: polar(a => .47 + .025 * Math.sin(17 * a) * Math.cos(5 * a)) },
  strappo3: { l: "Strappo lieve", p: rough(7, .045, 99) }, sasso: { l: "Sasso", p: polar(a => { const q = Math.pow(Math.pow(Math.abs(Math.sin(a)), 3.2) + Math.pow(Math.abs(Math.cos(a)), 3.2), -1 / 3.2); return .475 * q * (1 + .035 * Math.sin(2 * a + 1)); }) }
};

const uri = (w, h, body) => `url("data:image/svg+xml,${encodeURIComponent(`<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 ${w} ${h}">${body}</svg>`)}")`;
const TEX = {
  nessuna: ["Nessuna"],
  pois: ["Pois", c => `radial-gradient(circle at 25% 25%,${c} 17%,transparent 18%),radial-gradient(circle at 75% 75%,${c} 10%,transparent 11%)`],
  righe: ["Righe", c => `linear-gradient(${c} 50%,transparent 50%)`],
  quadretti: ["Quadretti", c => `linear-gradient(${c} 1px,transparent 1px),linear-gradient(90deg,${c} 1px,transparent 1px)`],
  seigaiha: ["Seigaiha", c => uri(40, 20, `<g fill="none" stroke="${c}" stroke-width="1.6">${[[20,20],[0,10],[40,10],[0,30],[40,30]].map(([x, y]) => [18,12,6].map(r => `<path d="M${x - r} ${y}a${r} ${r} 0 0 1 ${2 * r} 0"/>`).join("")).join("")}</g>`), .5],
  ghirigori: ["Ghirigori", c => uri(60, 60, `<g fill="none" stroke="${c}" stroke-width="4" stroke-linecap="round"><path d="M6 12q6-8 10 0t10 0"/><path d="M42 8q8 5 0 10t0 10"/><path d="M12 38q8 5 0 10t2 8"/><path d="M32 46q6-8 10 0t10 0"/></g>`)],
  pennellate: ["Pennellate", c => uri(40, 40, `<g fill="none" stroke="${c}"><path stroke-width="3" d="M0 7q10-4 20 0t20 0M0 27q10 4 20 0t20 0"/><path stroke-width="1.4" d="M0 15q10-3 20 0t20 0M0 36q10 3 20 0t20 0"/></g>`)],
  ritagli: ["Ritagli", c => uri(90, 90, `<g fill="${c}"><path d="M14 8c9-2 8 6 14 6s3 8-2 9 1 9-7 8-3-8-9-8-5-13 4-15z"/><path d="M62 48c4-10 14-6 11 1s9 4 7 11-11 1-12 8-12 4-9-4-1-8 3-16z"/><circle cx="24" cy="66" r="5"/><path d="M62 10l12 5-7 9z"/></g>`)],
  carta: ["Carta", c => uri(60, 60, `<g stroke="${c}" stroke-width="1" stroke-linecap="round"><path d="M5 9l5 2M31 5l-3 4M52 14l4-2M16 29l2 5M41 33l6 1M8 49l4-3M29 52l2 4M53 50l-4-2M23 16l3-1"/></g>`)],
  macchie: ["Macchie", c => `radial-gradient(circle at 22% 24%,${c},transparent 34%),radial-gradient(circle at 78% 66%,${c},transparent 28%)`],
  neve: ["Neve", c => uri(100, 100, `<g fill="none" stroke="${c}" stroke-width="2" stroke-linecap="round">${[[24,26,13],[74,70,9]].map(([x, y, r]) => [0, 60, 120].map(a => `<path transform="translate(${x} ${y}) rotate(${a})" d="M0-${r}V${r}M-${r * .3}-${r * .85}L0-${r * .55}L${r * .3}-${r * .85}M-${r * .3} ${r * .85}L0 ${r * .55}L${r * .3} ${r * .85}"/>`).join("")).join("")}</g><g fill="${c}"><circle cx="66" cy="18" r="3"/><circle cx="90" cy="36" r="2"/><circle cx="46" cy="52" r="2.4"/><circle cx="14" cy="66" r="3.2"/><circle cx="38" cy="86" r="2.6"/><circle cx="92" cy="94" r="2"/></g>`)],
  coriandoli: ["Coriandoli", c => uri(100, 100, `<g fill="${c}"><path d="M12 14l9 4-2 5-9-4zM58 8l5 8-4 3-5-8zM86 34l9-3 2 5-9 3zM34 44l8 6-3 4-8-6zM70 62l3 9-5 2-3-9zM14 78l9-3 2 5-9 3zM48 88l8 4-2 5-8-4z"/><circle cx="36" cy="22" r="3"/><circle cx="66" cy="38" r="2.6"/><circle cx="12" cy="52" r="3"/><circle cx="90" cy="80" r="3.2"/><circle cx="42" cy="70" r="2.4"/></g>`)],
  prato: ["Prato", c => uri(100, 100, `<g fill="none" stroke="${c}" stroke-width="2.4" stroke-linecap="round"><path d="M20 30q-1-9-6-12M20 30q0-9 1-14M20 30q2-8 7-10M72 84q-1-9-6-12M72 84q0-9 1-14M72 84q2-8 7-10"/></g><g fill="${c}">${[[70,28],[22,76]].map(([x, y]) => [0,72,144,216,288].map(a => `<circle cx="${(x + 5.4 * Math.sin(a / 57.3)).toFixed(1)}" cy="${(y - 5.4 * Math.cos(a / 57.3)).toFixed(1)}" r="3.4"/>`).join("")).join("")}</g>`)],
  ragnatele: ["Ragnatele", c => uri(120, 120, `<g fill="none" stroke="${c}" stroke-width="1.6" stroke-linecap="round"><path d="M0 0L62 6M0 0L52 30M0 0L30 52M0 0L6 62M20 2Q17 9 17 10Q10 17 2 20M38 4Q31 14 32 18Q20 20 18 32Q14 31 4 38M54 5Q44 20 45 26Q30 29 26 45Q20 44 5 54M90 60v22"/></g><g fill="${c}"><circle cx="90" cy="87" r="5"/><circle cx="90" cy="80" r="3"/></g><path fill="none" stroke="${c}" stroke-width="1.4" d="M86 85l-7-4M86 88l-8 1M87 90l-6 5M94 85l7-4M94 88l8 1M93 90l6 5"/>`)],
  velatura: ["Velatura", c => `radial-gradient(circle at 35% 25%,${c},transparent 70%)`]
};

// Come si muove lo sfondo, se è animato: classi "moto-" in animations.css. Le altre trame stanno ferme.
const MOTION = { neve: "cade", coriandoli: "cade", seigaiha: "onda", pennellate: "onda", pois: "scorre", righe: "scorre", ghirigori: "scorre", ritagli: "scorre", macchie: "respira", velatura: "respira" };
const motionOf = look => look.bgMove && has(MOTION, look.bgTex) ? MOTION[look.bgTex] : "";

// ANIMAZIONI: ogni nome ha la sua classe in animations.css
const REVEAL = { gira: "Gira", volta: "Volta pagina", salto: "Salto", timbro: "Timbro", sfuma: "Sfuma", sipario: "Sipario", marea: "Marea", taglio: "Taglio", morso: "Morso", nessuna: "Nessuna" };
const TYPING = { pop: "Pop", molla: "Molla", cade: "Cade", sfuma: "Sfuma", nessuna: "Nessuna" };
const REFUSE = { scuoti: "Scuote", gelatina: "Gelatina", inclina: "Dondola", nessuna: "Nessuna" };
const WIN = { onda: "Onda", salto: "Salto", giravolta: "Giravolta", battito: "Battito", campana: "Campana", nessuna: "Nessuna" };

// ---- INDIRIZZO: ogni valore ha il suo parametro, i colori "chiaro.<nome>" e "scuro.<nome>"
const PARTS = { // cosa si può prendere da uno stile e cosa da un altro
  colori: [], forme: ["shapes", "gap", "border", "outline", "round"],
  carattere: ["font", "weight", "letter", "lower"], trame: ["bgTex", "bgAlpha", "bgSize", "bgMove", "tileTex", "tileAlpha", "tileSize"],
  animazioni: ["reveal", "typing", "refuse", "win", "speed"], emoji: ["emoji"]
};
const NUMBERS = { // parametro, minimo, massimo
  gap: ["spazio", 0, 12], border: ["bordo", 0, 6], outline: ["contorno", 0, 6], round: ["angoli", 0, 24],
  weight: ["peso", 400, 900], letter: ["lettere", 36, 76],
  bgAlpha: ["sfondo.forza", 0, 100], bgSize: ["sfondo.misura", 8, 200], tileAlpha: ["caselle.forza", 0, 100], tileSize: ["caselle.misura", 5, 70],
  speed: ["velocita", 50, 200]
};
const CHOICES = { font: ["font", FONTS], bgTex: ["sfondo", TEX], tileTex: ["caselle", TEX], reveal: ["scopri", REVEAL], typing: ["scrivi", TYPING], refuse: ["rifiuta", REFUSE], win: ["vinci", WIN] };
// Il link sotto il risultato condiviso: non fa parte di nessuno stile, quindi resta quando si cambia stile
const FLAGS = { lower: "minuscole", bgMove: "sfondo.animato" }; // 1 o 0
const LINK = { si: "Sì", stile: "Sì, con questo stile", no: "No" };
// I messaggi di fine partita, per numero di tentativi. Come il link, restano quando si cambia stile:
// in look.ends ci sono solo quelli cambiati. PAROLA diventa la parola da indovinare.
const ENDS = { 1: "Alla prima! Incredibile", 2: "In due! Fantastico", 3: "In tre, che colpo!", 4: "In quattro, ben fatto", 5: "In cinque, ci sei", 6: "All’ultimo tentativo!", persa: "Era PAROLA" };
const END_LENGTH = 40;
const endOf = (look, k) => look.ends[k] || ENDS[k];
const MODES = { chiaro: "light", scuro: "dark" };
const has = (o, k) => Object.prototype.hasOwnProperty.call(o, k);
const clone = o => JSON.parse(JSON.stringify(o));
// Le tre emoji del risultato: giusta, altrove, assente. Null se non sono tre emoji diverse.
const emojiOf = text => {
  const all = typeof Intl !== "undefined" && Intl.Segmenter ? [...new Intl.Segmenter().segment(text)].map(x => x.segment) : [...text];
  const list = all.filter(x => x.trim());
  return list.length === 3 && new Set(list).size === 3 && list.every(x => x.length < 20 && /\p{Extended_Pictographic}|\p{Regional_Indicator}|\u20e3/u.test(x)) ? list : null;
};
const byId = id => STYLES.find(s => s.id === id);

// Le differenze di uno stile da un altro, come coppie [parametro, valore]
const diff = (part, s, base) => {
  const out = [];
  if (part === "colori") {
    for (const m in MODES) for (const k of KEYS) if (s[MODES[m]][k] !== base[MODES[m]][k]) out.push([`${m}.${k}`, s[MODES[m]][k].slice(1)]);
  } else for (const k of PARTS[part]) {
    const a = s.look[k], b = base.look[k];
    if (k === "shapes") { for (const x in a) if (a[x] !== b[x]) out.push([`forma.${x}`, a[x]]); }
    else if (a !== b) out.push(has(FLAGS, k) ? [FLAGS[k], a ? "1" : "0"] : k === "emoji" ? ["emoji", a] : [(CHOICES[k] || NUMBERS[k])[0], String(a)]);
  }
  return out;
};
// Lo stile più vicino a ogni parte. A parità vince quello che ha più parti uguali,
// e quello di sempre viene per ultimo.
const nearest = s => {
  const parts = Object.keys(PARTS), all = [...STYLES.slice(1), STYLES[0]].map(b => ({ id: b.id, diffs: parts.map(p => diff(p, s, b)) }));
  const main = all.reduce((a, b) => b.diffs.filter(d => !d.length).length > a.diffs.filter(d => !d.length).length ? b : a);
  const near = parts.map((p, i) => [main, ...all].reduce((a, b) => b.diffs[i].length < a.diffs[i].length ? b : a)).map((n, i) => ({ part: parts[i], id: n.id, diff: n.diffs[i] }));
  return { main: main.id, near };
};

// Da quale stile viene ogni parte: "" se è stata cambiata
const sources = s => Object.fromEntries(nearest(s).near.map(n => [n.part, n.diff.length ? "" : n.id]));

const toQuery = (s, isDark) => {
  const { main, near } = nearest(s), q = new URLSearchParams({ stile: main });
  for (const n of near) if (n.id !== main) q.set(n.part, n.id);
  for (const n of near) for (const [k, v] of n.diff) q.set(k, v);
  if (s.look.link !== "si") q.set("link", s.look.link);
  for (const k in ENDS) if (s.look.ends[k]) q.set(`fine.${k}`, s.look.ends[k]);
  if (isDark !== undefined) q.set("tema", isDark ? "scuro" : "chiaro");
  return q.toString();
};

// Lo stile scritto in un indirizzo, o null se non ce n'è. Ciò che non si riconosce si ignora.
const fromQuery = search => {
  const q = new URLSearchParams(search), main = byId(q.get("stile"));
  let found = !!main;
  const s = clone(main || byId("oggi"));
  for (const p in PARTS) {
    const from = byId(q.get(p)); if (!from) continue;
    found = true;
    if (p === "colori") { s.light = clone(from.light); s.dark = clone(from.dark); }
    else for (const k of PARTS[p]) s.look[k] = clone(from.look[k]);
  }
  for (const m in MODES) for (const k of KEYS) {
    const v = q.get(`${m}.${k}`);
    if (v && /^#?[0-9a-f]{6}$/i.test(v)) { s[MODES[m]][k] = "#" + v.replace("#", "").toLowerCase(); found = true; }
  }
  for (const x in s.look.shapes) { const v = q.get(`forma.${x}`); if (v && has(SHAPES, v)) { s.look.shapes[x] = v; found = true; } }
  for (const k in CHOICES) { const [name, all] = CHOICES[k], v = q.get(name); if (v && has(all, v)) { s.look[k] = v; found = true; } }
  for (const k in NUMBERS) {
    const [name, min, max] = NUMBERS[k], v = q.get(name);
    if (v && isFinite(v)) { s.look[k] = Math.round(Math.max(min, Math.min(max, Number(v)))); found = true; }
  }
  const emoji = emojiOf(q.get("emoji") || ""), link = q.get("link");
  if (emoji) { s.look.emoji = emoji.join(""); found = true; }
  if (link && has(LINK, link)) { s.look.link = link; found = true; }
  for (const k in ENDS) {
    const v = [...(q.get(`fine.${k}`) || "").replace(/\s+/g, " ").trim()].slice(0, END_LENGTH).join("").trim();
    if (v) { if (v !== ENDS[k]) s.look.ends[k] = v; found = true; }
  }
  for (const k in FLAGS) { const v = q.get(FLAGS[k]); if (v === "1" || v === "0") { s.look[k] = v === "1"; found = true; } }
  return found ? { light: s.light, dark: s.dark, look: s.look } : null;
};
const themeOf = search => { const t = new URLSearchParams(search).get("tema"); return has(MODES, t || "") ? MODES[t] : null; };

// ---- DISEGNO
const alpha = (hex, percent) => hex + Math.round(percent * 2.55).toString(16).padStart(2, "0");
const polygon = sh => sh.p ? `polygon(${sh.p.map(p => p.map(v => (v * 100).toFixed(1) + "%").join(" ")).join(",")})` : "";
const texture = (name, color, percent) => TEX[name][1] ? TEX[name][1](alpha(color, percent)) : "";
const ratio = name => TEX[name][2] || 1;

// Lo stile come lo vuole Elm (src/Theme.elm): solo numeri e CSS già pronto
const forElm = s => {
  const L = s.look;
  const theme = t => ({
    colors: Object.fromEntries(KEYS.map(k => [k, [1, 3, 5].map(i => parseInt(t[k].substr(i, 2), 16))])),
    pageImage: texture(L.bgTex, t.texture, L.bgAlpha), exactImage: texture(L.tileTex, t.exactInk, L.tileAlpha),
    presentImage: texture(L.tileTex, t.presentInk, L.tileAlpha), missingImage: texture(L.tileTex, t.missingInk, L.tileAlpha)
  });
  const shape = x => { const sh = SHAPES[x]; return { corners: sh.r || [], polygon: polygon(sh), scale: sh.s || 1, dx: sh.dx || 0, dy: sh.dy || 0 }; };
  return {
    light: theme(s.light), dark: theme(s.dark),
    messages: { won: [1, 2, 3, 4, 5, 6].map(n => endOf(L, n)), lost: endOf(L, "persa") },
    sharing: { emoji: emojiOf(L.emoji), hasLink: L.link !== "no" },
    look: {
      font: L.font, isSerif: FONTS[L.font] === "serif", isWide: WIDE.includes(L.font), weight: L.weight, letter: L.letter, lower: L.lower,
      gap: L.gap, border: L.border, outline: L.outline, round: L.round, pageSize: L.bgSize, pageRatio: ratio(L.bgTex), pageMotion: motionOf(L), tileSize: L.tileSize, tileRatio: ratio(L.tileTex),
      reveal: L.reveal, typing: L.typing, refuse: L.refuse, win: L.win, speed: L.speed,
      shapes: Object.fromEntries(Object.entries(L.shapes).map(([k, x]) => [k, shape(x)]))
    }
  };
};

return { KEYS, FONTS, WIDE, SHAPES, TEX, REVEAL, TYPING, REFUSE, WIN, MOTION, LINK, ENDS, END_LENGTH, STYLES, PARTS, NUMBERS, byId, emojiOf, clone, motionOf, endOf, sources, toQuery, fromQuery, themeOf, alpha, polygon, texture, ratio, forElm };
})();

if (typeof module !== "undefined") module.exports = Stili;
