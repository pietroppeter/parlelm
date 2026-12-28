// L'editor di stile: gli stili e i loro parametri sono in ../styles.js.
// L'anteprima ridisegna in HTML ciò che nel gioco fa src/View.elm.
(function () {
const { KEYS, FONTS, SHAPES, TEX, REVEAL, TYPING, REFUSE, WIN, STYLES, NUMBERS, byId, clone, alpha } = Stili;
const $ = s => document.querySelector(s);
const esc = s => String(s).replace(/[&<>"']/g, c => `&#${c.charCodeAt(0)};`);
const NAMES = {
  "Pagina": { background: "Sfondo", surface: "Finestre", ink: "Testo", muted: "Testo secondario", line: "Caselle vuote", accent: "Accento e INVIO", accentInk: "Testo sull’accento" },
  "Lettera giusta": { exact: "Al posto giusto", exactInk: "La sua lettera" },
  "Lettera altrove": { present: "In un altro posto", presentInk: "La sua lettera" },
  "Lettera assente": { missing: "Assente", missingInk: "La sua lettera" },
  "Scrittura": { typed: "Lettera scritta", typedLine: "Il suo bordo", key: "Tasti" },
  "Disegno": { edge: "Contorno", texture: "Trama dello sfondo" }
};
const PAIRS = { ink: ["background","surface","typed","key"], muted: ["background","surface"], accent: ["background"], accentInk: ["accent"], exactInk: ["exact"], presentInk: ["present"], missingInk: ["missing"] };
const STATES = { exact: "Al posto giusto", present: "In un altro posto", missing: "Assente", typed: "Scritta o vuota", key: "Tasti" };
const TABS = { guida: "Guida", versioni: "Versioni", colori: "Colori", forme: "Forme", carattere: "Carattere", trame: "Trame", animazioni: "Animazioni", messaggi: "Messaggi", condivisione: "Condivisione", salva: "Salva" };
const PICKS = [["Di festa, per Natale", "natale"], ["Allegro, per giocare con i bambini", "carle"], ["Tranquillo, che non stanca gli occhi", "iwasaki"], ["Chiaro e deciso, si legge da lontano", "bruna"], ["Elegante, con un’aria antica", "hokusai"], ["Semplice, solo forme e colori", "munari"], ["Pazzo, che si fa notare", "kusama"]];
const EMOJI = ["🟩🟨⬛", "💚💛🖤", "🍓🍌🫐", "🍕🍋🧄", "🐸🐥🐜", "⭐🌙☁️", "😍🤔😴", "👍👀👎"]; // oltre a quelle degli stili
const PLACES = ["Al posto giusto", "In un altro posto", "Assente"];
const FESTE = ["natale", "capodanno", "pasqua", "ferragosto", "halloween"].map(byId), ARTISTI = STYLES.filter(s => s.id !== "oggi" && !FESTE.includes(s));

// ---- stato
const from = s => ({ light: clone(s.light), dark: clone(s.dark), look: clone(s.look) });
let S = from(byId("munari")), src = Stili.sources(S), dark = false, tab = "versioni", screen = "gioco", past = [], next = [], lastKey = "", lastT = 0, slot = "exact", focusKey = "", draftName = "";
const SECRET = "FIORE";
let guesses = ["CARTE", "SOGNI"], cur = "FIO", flipping = false, motion = "", timer = 0; // motion: l’animazione da mostrare al prossimo disegno
const KEEP = "parlelm-editor", KEEPV = "parlelm-editor-versioni";
const query = () => Stili.toQuery(S, dark);
const title = () => { const ids = Object.values(src); return ids[0] && ids.every(i => i === ids[0]) ? byId(ids[0]).name : "Il mio stile"; };
// Lo stile con cui si è arrivati qui dal gioco: "Torna al gioco" lo ritrova, anche ricaricando la pagina
const arrived = Stili.fromQuery(location.search);
const home = history.state?.home ?? (arrived ? "?" + Stili.toQuery(arrived) : "");
$("#home").href = "../" + home;
let urlT;
const persist = () => { // l’indirizzo segue lo stile, così anche l’editor si può mandare a qualcuno
  clearTimeout(urlT);
  urlT = setTimeout(() => { const q = query(); history.replaceState({ home }, "", "?" + q); try { localStorage.setItem(KEEP, q); } catch (e) {} }, 300);
};
const change = (fn, key = "") => { // modifiche ravvicinate dello stesso valore si annullano insieme
  const now = Date.now();
  if (!key || key !== lastKey || now - lastT > 900) { past.push(JSON.stringify(S)); if (past.length > 200) past.shift(); }
  next = []; lastKey = key; lastT = now; fn(S); src = Stili.sources(S); draw(); persist();
};
const step = (a, b) => { if (!a.length) return; b.push(JSON.stringify(S)); S = JSON.parse(a.pop()); src = Stili.sources(S); lastKey = ""; draw(); body(); persist(); };
const T = () => S[dark ? "dark" : "light"];

// ---- colori
const lum = h => { const c = [1, 3, 5].map(i => parseInt(h.substr(i, 2), 16) / 255).map(v => v <= .03928 ? v / 12.92 : ((v + .055) / 1.055) ** 2.4); return .2126 * c[0] + .7152 * c[1] + .0722 * c[2]; };
const contrast = (a, b) => { const x = lum(a), y = lum(b); return (Math.max(x, y) + .05) / (Math.min(x, y) + .05); };
const hsl = h => { const [r, g, b] = [1, 3, 5].map(i => parseInt(h.substr(i, 2), 16) / 255), M = Math.max(r, g, b), m = Math.min(r, g, b), d = M - m, l = (M + m) / 2; let k = 0; if (d) k = M === r ? ((g - b) / d + 6) % 6 : M === g ? (b - r) / d + 2 : (r - g) / d + 4; return [k * 60, d ? d / (1 - Math.abs(2 * l - 1)) : 0, l]; };
const hex = (h, s, l) => { const f = n => { const k = (n + h / 30) % 12; return Math.round(255 * (l - s * Math.min(l, 1 - l) * Math.max(-1, Math.min(k - 3, 9 - k, 1)))).toString(16).padStart(2, "0"); }; return "#" + f(0) + f(8) + f(4); };
const fix = (t, k) => { // sposta solo la luminosità, finché si legge su tutti i suoi fondi
  const [h, s, l] = hsl(t[k]), ok = c => PAIRS[k].every(b => contrast(c, t[b]) >= 4.5);
  for (let d = 0; d <= 1; d += .01) for (const x of [l - d, l + d]) if (x >= 0 && x <= 1) { const c = hex(h, s, x); if (ok(c)) return c; }
  const worst = c => Math.min(...PAIRS[k].map(b => contrast(c, t[b]))); return worst("#000000") > worst("#ffffff") ? "#000000" : "#ffffff";
};

// ---- disegno
const clip = (sh, w, h) => sh.r ? `border-radius:${sh.r.map(x => (x * Math.min(w, h)).toFixed(1) + "px").join(" ")}` : `clip-path:${Stili.polygon(sh)}`;
const tex = (name, c, a, size) => { const css = Stili.texture(name, c, a); return css && `background-image:${css.replace(/"/g, "'")};background-size:${size}px ${size * Stili.ratio(name)}px;`; };
const tile = (st, ch, w, h, X, t, o = {}) => {
  const L = X.look, kind = { empty: "typed", typed: "typed", enter: "key", back: "key" }[st] || st, sh = SHAPES[L.shapes[kind]], solved = "exact present missing".includes(st);
  const fill = { empty: t.background, typed: t.typed, enter: t.accent, back: t.key }[st] || t[st], ink = { exact: t.exactInk, present: t.presentInk, missing: t.missingInk, enter: t.accentInk }[st] || t.ink;
  const k = Math.min(w, h) / 66, isKey = kind === "key" || o.key;
  let bw = st === "empty" || st === "typed" ? L.border : L.outline; bw = bw && Math.max(1, bw * (isKey ? .6 : Math.min(1, k + .15)));
  const line = st === "empty" ? t.line : st === "typed" ? t.typedLine : t.edge;
  const paint = `background-color:${fill};` + (solved ? tex(L.tileTex, ink, L.tileAlpha, L.tileSize * Math.max(.45, Math.min(1, k * 1.2))) : "");
  const inner = `<i style="inset:${bw}px;${clip(sh, w - 2 * bw, h - 2 * bw)};${paint}"></i>`;
  const fs = o.fs || Math.min(w, h) * L.letter / 100 * (sh.s || 1), tag = o.tag || "span", low = L.lower && ch.length < 6 ? ch.toLowerCase() : ch;
  return `<${tag} class="t ${o.cls || ""}" ${o.attr || ""} style="width:${w}px;height:${h}px;color:${ink};font-size:${fs.toFixed(1)}px;${o.style || ""}"><i style="${clip(sh, w, h)};background:${bw ? line : "none"}">${inner}</i><b style="transform:translate(${(sh.dx || 0) * w}px,${(sh.dy || 0) * h}px)">${o.html || esc(low)}</b>${o.face ? `<span class="face">${tile("typed", ch, w, h, X, t)}</span>` : ""}</${tag}>`;
};
const match = (g, s) => { const r = Array(5).fill("missing"), left = [...s]; [...g].forEach((c, i) => { if (s[i] === c) { r[i] = "exact"; left[i] = ""; } }); [...g].forEach((c, i) => { if (r[i] !== "exact") { const j = left.indexOf(c); if (j >= 0) { r[i] = "present"; left[j] = ""; } } }); return r; };
const type = X => `font-family:'${X.look.font}',${FONTS[X.look.font]};font-weight:${X.look.weight};`;
const mini = (X, t, w) => `<span class="mini" style="${type(X)}gap:${Math.min(6, X.look.gap) * .7}px">${[["CARTE"], ["FIORE"]].map(([g]) => `<span class="row" style="gap:${Math.min(6, X.look.gap) * .7}px">${match(g, "FIORE").map((m, i) => tile(m, g[i], w, w, X, t)).join("")}</span>`).join("")}</span>`;
const ICON = { help: '<path d="M8.5 8.8a3.6 3.6 0 1 1 5.4 3.1c-1.3.8-1.9 1.5-1.9 2.9M12 19v.01"/>', cal: '<path d="M5 6h14v14H5zM5 10.5h14M9 3.5V7M15 3.5V7"/>', chart: '<path d="M6 20v-7M12 20V5M18 20v-10"/>', send: '<path d="M20.5 3.5L10 14M20.5 3.5L14 20.5L10 14L3.5 10z"/>', palette: '<path d="M12 3.5a8.5 8.5 0 1 0 0 17c1.6 0 2.2-1.1 1.8-2.3c-.5-1.5.4-2.7 2-2.7h2c1.6 0 2.7-1.3 2.7-3c0-5-3.8-9-8.5-9zM7.6 12.5v.01M9.6 8.2v.01M14.4 8.2v.01"/>', close: '<path d="M6 6l12 12M18 6L6 18"/>', back: '<path d="M9 6h11v12H9L3.5 12zM12.5 9.8l4 4.4M16.5 9.8l-4 4.4"/>' };
const ico = n => `<svg width="24" height="24" viewBox="0 0 24 24" aria-hidden="true">${ICON[n]}</svg>`;

// La partita finita che si vede nell’anteprima: vinta al tentativo endShown, o persa
let endShown = "3";
const ending = () => { const tries = ["CARTE", "SOGNI", "PORTE", "FORTE", "FIERE", "FIERA"]; return endShown === "persa" ? tries : [...tries.slice(0, endShown - 1), SECRET]; };
const endText = k => { const text = Stili.endOf(S.look, k); return k !== "persa" ? text : text.includes("PAROLA") ? text.replaceAll("PAROLA", SECRET) : `${text} Era ${SECRET}`; }; // come src/Messages.elm
const game = () => {
  const t = T(), L = S.look, drift = Stili.motionOf(L), shown = screen === "vinta", list = shown ? ending() : guesses, typed = shown ? "" : cur, won = shown && endShown !== "persa";
  const side = Math.min(66, Math.floor((374 - 16 - 4 * L.gap) / 5), Math.floor((720 - 56 - 32 - 184 - 24 - 5 * L.gap) / 6));
  const btn = (s, on) => `<span class="btn" style="border-radius:${L.round}px;${on ? `background:${t.accent};color:${t.accentInk}` : `box-shadow:inset 0 0 0 2px ${t.typedLine}`}">${s}</span>`;
  const winner = list.indexOf(SECRET);
  const rows = Array.from({ length: 6 }, (_, r) => {
    const g = list[r], m = g && match(g, SECRET);
    return `<div class="row ${motion === "refuse" && r === list.length ? `refuse-${L.refuse}-a` : ""}" style="gap:${L.gap}px">${[0,1,2,3,4].map(i => { const reveal = motion === "reveal" && r === list.length - 1, st = m ? m[i] : r === list.length && typed[i] ? "typed" : "empty"; return tile(st, g ? g[i] : r === list.length ? typed[i] || "" : "", side, side, S, t, { tag: "button", attr: `data-go="${st === "empty" ? "line" : st}" aria-label="Cambia il colore: ${st === "empty" ? "casella vuota" : STATES[st]}"`, face: reveal, cls: `col-${i} ` + (reveal ? `reveal-${L.reveal}` : motion === "win" && r === winner ? `win-${L.win}` : st === "typed" && (motion === "typing" || motion === "last" && i === typed.length - 1) ? `typing-${L.typing}` : "") }); }).join("")}</div>`; }).join("");
  const known = {}, seen = flipping ? list.slice(0, -1) : list, rank = { missing: 1, present: 2, exact: 3 };
  seen.forEach(g => match(g, SECRET).forEach((m, i) => { if (rank[m] > (rank[known[g[i]]] || 0)) known[g[i]] = m; }));
  const kw = Math.floor((374 - 54) / 10), key = (c, st, w, label, html) => tile(st, c, w, 52, S, t, { tag: "button", key: 1, fs: c === "INVIO" ? (Stili.WIDE.includes(L.font) ? 9.5 : 12.5) : 19 * Math.min(1.1, L.letter / 54), html, attr: `data-key="${c}" aria-label="${label || c}"` });
  const kb = `<div class="kb" style="gap:6px">${["QWERTYUIOP", "ASDFGHJKL", "ZXCVBNM"].map((r, i) => `<div class="row" style="gap:6px">${i === 2 ? key("INVIO", "enter", 50) : ""}${[...r].map(c => key(c, known[c] || "key", kw)).join("")}${i === 2 ? key("CANC", "back", 50, "Cancella", ico("back")) : ""}</div>`).join("")}</div>`;
  const over = guesses.includes(SECRET) || guesses.length >= 6;
  const result = list.includes(SECRET) ? list.indexOf(SECRET) + 1 : "persa";
  const end = `<div class="end"><span id="endmsg" style="font-size:26px;line-height:1.2;padding:0 12px">${esc(endText(result))}</span><span style="display:flex;gap:10px">${btn("Condividi", 1)}${shown ? btn("Partite passate") : `<button data-again class="btn" style="color:inherit;font:inherit;font-size:17px;border-radius:${L.round}px;box-shadow:inset 0 0 0 2px ${t.typedLine}">Rigioca</button>`}</span><span style="font-size:16px;color:${t.muted}">Prossima parola tra 03:46:12</span></div>`;
  return `<div class="g" style="${type(S)}color:${t.ink};background-color:${t.background};${drift ? "" : tex(L.bgTex, t.texture, L.bgAlpha, L.bgSize)}">${drift ? `<div class="moving moto-${drift}" style="--image:${Stili.texture(L.bgTex, t.texture, L.bgAlpha).replace(/"/g, "'")};--w:${L.bgSize};--h:${L.bgSize * Stili.ratio(L.bgTex)};--since:-${Math.round(performance.now())}ms"><div><div></div></div><div><div></div></div></div>` : ""}
  <div class="top"><span>parl<span style="color:${t.accent}">elm</span></span><span class="ic">${["help","cal","chart","send","palette"].map(n => `<span>${ico(n)}</span>`).join("")}</span></div>
  <div class="sub" style="color:${t.muted}">Anteprima: la parola è FIORE</div>
  <div class="board" style="gap:${L.gap}px">${rows}</div>${shown || over && !flipping ? end : kb}</div>${dialog(t, L, btn)}`;
};
const dialog = (t, L, btn) => {
  let title, html;
  if (screen === "calendario") {
    title = "Partite passate"; const lost = [3, 14], open = [5, 12, 19], day = d => d > 22 ? `<span style="color:${t.muted};opacity:.55">${d}</span>` : open.includes(d) ? tile("empty", String(d), 38, 38, S, { ...t, background: t.surface }, { fs: 16 }) : tile(lost.includes(d) ? "missing" : d === 22 ? "present" : "exact", String(d), 38, 38, S, t, { fs: 16 });
    html = `<div style="text-align:center;margin-bottom:12px">dicembre 2026</div><div class="cal">${[..."LMMGVSD"].map(d => `<span style="font-size:14px;color:${t.muted}">${d}</span>`).join("")}<span></span>${Array.from({ length: 31 }, (_, i) => day(i + 1)).join("")}</div><div style="display:flex;gap:14px;justify-content:center;margin-top:16px;font-size:15px;color:${t.muted}">${[["exact","vinta"],["missing","persa"],["present","in corso"]].map(([s, l]) => `<span style="display:flex;gap:6px;align-items:center">${tile(s, "", 16, 16, S, t)}${l}</span>`).join("")}</div>`;
  } else if (screen === "aiuto") {
    title = "Come si gioca";
    html = `<p style="line-height:1.4">Indovina la parola del giorno: cinque lettere, sei tentativi.</p>${[["exact","P","La lettera c’è ed è al posto giusto."],["present","A","La lettera c’è, ma in un altro posto."],["missing","R","La lettera non c’è."]].map(([s, c, l]) => `<div class="ex">${tile(s, c, 48, 48, S, t)}<span style="line-height:1.3">${l}</span></div>`).join("")}<p style="color:${t.muted};font-size:16px;margin-top:16px;line-height:1.4">La parola cambia a mezzanotte, ora solare italiana, ed è la stessa per tutti.</p><div style="text-align:center">${btn("Gioca", 1)}</div>`;
  } else if (screen === "statistiche") {
    title = "Statistiche";
    html = `<div style="display:flex;text-align:center;margin-bottom:22px">${[["22","giocate"],["91%","vinte"],["8","di fila"],["9","record"]].map(([a, b]) => `<span style="flex:1"><span style="font-size:29px;display:block">${a}</span><span style="font-size:14px;color:${t.muted}">${b}</span></span>`).join("")}</div><div style="margin-bottom:10px">Tentativi per vincere</div>${[0, 2, 6, 7, 4, 1].map((n, i) => `<div style="display:flex;gap:10px;align-items:center;height:26px;font-size:16px"><span style="width:12px">${i + 1}</span><span style="width:${n * 11}%;height:20px;background:${t.exact};border-radius:0 4px 4px 0"></span><span style="color:${t.muted}">${n}</span></div>`).join("")}`;
  } else return "";
  return `<div class="dlg" style="${type(S)}--w:${L.weight};color:${t.ink};background:${alpha(dark ? "#0a040a" : t.ink, dark ? 65 : 45)}"><div style="background:${t.surface};border-radius:${Math.min(28, L.round * 1.17)}px"><h3>${title}${ico("close")}</h3>${html}</div></div>`;
};
const message = () => { // come shareText in src/Game.elm
  const [exact, present, missing] = Stili.emojiOf(S.look.emoji), e = { exact, present, missing }, base = new URL("../", location.href).href;
  return ["Parlelm 1814 3/6", ...["CARTE", "SOGNI", SECRET].map(g => match(g, SECRET).map(m => e[m]).join("")), ...(S.look.link === "no" ? [] : [S.look.link === "stile" ? base + "?" + Stili.toQuery(S) : base])].join("\n");
};
const link = () => new URL("../?" + query(), location.href).href;
const fit = () => { const f = $("#fit"), k = Math.min(1.15, f.clientWidth / 390, f.clientHeight / 720); $("#phone").style.transform = `scale(${k}) translateX(-50%)`; $("#phone").style.top = Math.max(0, (f.clientHeight - 720 * k) / 2) + "px"; };
const draw = () => {
  const t = T(), st = $("#stage").style, h = document.activeElement?.closest?.("#phone") && (document.activeElement.dataset.key);
  $("#phone").style.setProperty("--beat", 36000 / S.look.speed + "ms");
  $("#phone").innerHTML = game(); motion = ""; if (h) $(`#phone [data-key="${h}"]`)?.focus();
  st.setProperty("--st", t.key === t.background ? t.accent : t.key); st.setProperty("--stbg", t.background); st.setProperty("--stfg", contrast(t.ink, t.background) > 4.5 ? t.ink : lum(t.background) > .18 ? "#111111" : "#ffffff");
  $("#undo").disabled = !past.length; $("#redo").disabled = !next.length;
  $("#mode").setAttribute("aria-pressed", dark); $("#mode").textContent = dark ? "Tema chiaro" : "Tema scuro"; $("#screen").value = screen; $("#play").href = "../?" + query(); if ($("#link")) $("#link").textContent = link(); if ($("#msg")) $("#msg").textContent = message();
};

// ---- pannelli
const slider = (k, l, a, b, u = "") => `<label class="sl" for="r-${k}"><span>${l}</span><input id="r-${k}" type="range" data-num="${k}" min="${a}" max="${b}" step="${k === "weight" ? 100 : 1}" value="${S.look[k]}"><output>${S.look[k]}${u}</output></label>`;
const opts = (list, on, attr, draw1, cls = "") => `<div class="opts ${cls}">${list.map(k => `<button class="opt" ${attr}="${esc(k)}" aria-pressed="${k === on}">${draw1(k)}</button>`).join("")}</div>`;
const texSw = (which) => k => { const t = T(), bg = which === "bgTex"; return `<span class="sw" style="background-color:${bg ? t.background : t.exact};${tex(k, bg ? t.texture : t.exactInk, 80, k === "macchie" || k === "velatura" ? 60 : 22)}box-shadow:0 0 0 1px var(--rule)"></span>${TEX[k][0]}`; };
const moving = () => Stili.MOTION[S.look.bgTex] ? `<div class="seg" role="group" aria-label="Movimento dello sfondo"><button data-move="0" aria-pressed="${!S.look.bgMove}">Fermo</button><button data-move="1" aria-pressed="${S.look.bgMove}">Animato</button></div>` : `<p class="soft">Questo sfondo sta fermo. Si possono animare: ${Object.keys(Stili.MOTION).map(k => TEX[k][0].toLowerCase()).join(", ")}.</p>`;
const TRIES = { 1: "Al primo tentativo", 2: "In due", 3: "In tre", 4: "In quattro", 5: "In cinque", 6: "In sei", persa: "Dopo sei tentativi" };
const endField = k => `<label class="end-field" for="end-${k}"><span>${TRIES[k]}</span><input id="end-${k}" data-end="${k}" maxlength="${Stili.END_LENGTH}" autocomplete="off" placeholder="${esc(Stili.ENDS[k])}" value="${esc(Stili.endOf(S.look, k))}"></label>`;
const warnings = () => { const t = T(); for (const k in PAIRS) { const el = $(`[data-warn="${k}"]`); if (!el) continue; const bad = PAIRS[k].filter(b => contrast(t[k], t[b]) < 4.5); el.hidden = !bad.length; if (bad.length) el.firstChild.textContent = `Si legge poco (${Math.min(...bad.map(b => contrast(t[k], t[b]))).toFixed(1)} su 4,5).`.replace(".", ","); } };
const RADIO = { reveal: ["Le lettere si scoprono", REVEAL], typing: ["Scrivi una lettera", TYPING], refuse: ["La parola non va bene", REFUSE], win: ["Hai indovinato", WIN] };
const PANEL = {
  guida: () => `<h2>Come scegliere un tema</h2><p>Un tema è il vestito del gioco: colori, forme, lettere e movimenti. Le regole e le parole non cambiano, e qui non puoi rompere niente.</p>
<h2>Che aria vuoi dare al gioco?</h2><p class="soft">Tocca una frase e guarda l’anteprima.</p><div class="picks">${PICKS.map(([l, id]) => { const s = byId(id), t = s[dark ? "dark" : "light"]; return `<button class="pick" data-style="${id}" aria-pressed="${Object.values(src).every(x => x === id)}" style="background:${t.background};color:${t.ink}">${mini(s, t, 24)}<span class="w">${l}</span></button>`; }).join("")}</div>
<h2>Passo per passo</h2><ol class="steps">
<li><strong>Scegli una versione</strong><p>Parti da una delle frasi qui sopra, oppure guarda tutte le altre in <button class="lk" data-tab="versioni">Versioni</button>. Tocca e il gioco cambia subito.</p></li>
<li><strong>Prova a giocare</strong><p>Nell’anteprima puoi scrivere: la parola è FIORE. Chiediti se leggi bene le lettere e se distingui a colpo d’occhio quella giusta, quella nel posto sbagliato e quella che non c’è.</p></li>
<li><strong>Guardalo anche di sera</strong><p>Premi “Tema scuro”: ogni versione ne ha uno.</p></li>
<li><strong>Cambia qualcosa, se ti va</strong><p>Nelle altre schede ci sono i <button class="lk" data-tab="colori">colori</button>, le <button class="lk" data-tab="forme">forme</button>, il carattere e i movimenti. In <button class="lk" data-tab="messaggi">Messaggi</button> scrivi cosa dice il gioco a fine partita. Se non ti piace, la freccia ↶ torna indietro.</p></li>
<li><strong>Gioca</strong><p>Premi “Gioca così”: si apre il gioco vero, con la parola di oggi e il tuo tema. Per tornare qui premi la tavolozza in alto a destra nel gioco.</p></li>
<li><strong>Tieni l’indirizzo</strong><p>Il tema è scritto nell’indirizzo della pagina. Salvala nei preferiti per ritrovarlo, o premi <button class="lk" data-copy>Copia il link</button> e mandalo a un amico. Se apri il gioco senza quell’indirizzo rivedi il tema di sempre, ma le tue partite ci sono tutte.</p></li>
<li><strong>Scegli cosa mandi agli amici</strong><p>In <button class="lk" data-tab="condivisione">Condivisione</button> cambi le emoji del risultato e decidi se metterci il link.</p></li></ol>`,
  animazioni: () => `<p class="soft">Tocca un’animazione per vederla nell’anteprima.</p>${Object.entries(RADIO).map(([k, [l, all]]) => `<h2>${l}</h2>${opts(Object.keys(all), S.look[k], `data-anim="${k}" data-name`, x => all[x]).replaceAll('class="opt"', 'class="opt demo"')}`).join("")}<h2>Sfondo</h2>${moving()}<h2>Velocità</h2>${slider("speed", "Per cento", 50, 200)}<p class="soft">Chi ha chiesto al telefono o al computer di ridurre i movimenti non vede animazioni.</p>`,
  condivisione: () => { const all = [...new Set([...STYLES.map(s => s.look.emoji), ...EMOJI])], mine = Stili.emojiOf(S.look.emoji);
    return `<p class="soft">Il messaggio che parte quando premi “Condividi” a fine partita.</p><p id="msg"></p>
<h2>Emoji</h2>${opts(all, S.look.emoji, "data-emoji", x => x, "emoji")}<h2>Le tue emoji</h2><div class="own">${PLACES.map((l, i) => `<label for="em-${i}"><input id="em-${i}" data-em="${i}" value="${mine[i]}" autocomplete="off" spellcheck="false">${l}</label>`).join("")}</div><p id="emwarn" role="status" hidden></p><p class="soft">Tocca una casella e scegli un’emoji dalla tastiera: prende il posto di quella che c’era.</p>
<h2>Link al gioco</h2><div class="seg">${Object.entries(Stili.LINK).map(([k, l]) => `<button data-link="${k}" aria-pressed="${S.look.link === k}">${l}</button>`).join("")}</div><p class="soft">“Con questo stile” fa aprire il gioco vestito come il tuo. Se sfidi un amico con una parola scelta da te il link c’è sempre, perché serve per giocare.</p>`; },
  messaggi: () => `<p class="soft">Cosa dice il gioco alla fine della partita. Tocca un messaggio per vederlo nell’anteprima e scrivi il tuo.</p>
<h2>Se vinci</h2>${[1, 2, 3, 4, 5, 6].map(endField).join("")}<h2>Se perdi</h2>${endField("persa")}<p class="soft">Dove scrivi PAROLA, in maiuscolo, il gioco mette la parola da indovinare. Se non la scrivi la aggiunge in fondo.</p><div class="act"><button class="b alt" data-ends-reset ${Object.keys(S.look.ends).length ? "" : "disabled"}>Rimetti i messaggi di sempre</button></div>`,
  versioni: () => `<p class="soft">Tocca una versione per vederla nel gioco, poi cambiala come vuoi. Ognuna ha il tema chiaro e quello scuro. <a href="#guida">Come si sceglie?</a></p>${[["Per le feste", FESTE], ["Ispirate ad artisti e disegnatori", [...ARTISTI, byId("oggi")]]].map(([l, list]) => `<h2>${l}</h2><div class="cards">${list.map(s => { const t = s[dark ? "dark" : "light"]; return `<button class="card" data-style="${s.id}" aria-pressed="${Object.keys(Stili.PARTS).every(p => src[p] === s.id)}" style="background-color:${t.background};color:${t.ink};${tex(s.look.bgTex, t.texture, s.look.bgAlpha * .6, s.look.bgSize * .8)}">${mini(s, t, 27)}<strong style="${type(s)}">${s.name}</strong><span class="w">${s.who}</span><span class="s">${s.story}</span></button>`; }).join("")}</div>`).join("")}`,
  colori: () => { const t = T(); return `<div class="seg"><button data-mode="0" aria-pressed="${!dark}">Tema chiaro</button><button data-mode="1" aria-pressed="${dark}">Tema scuro</button></div>${Object.entries(NAMES).map(([g, ks]) => `<h2>${g}</h2><div class="cols">${Object.entries(ks).map(([k, l]) => `<div class="col ${focusKey === k ? "on" : ""}" data-row="${k}"><input type="color" id="c-${k}" data-col="${k}" value="${t[k]}" aria-label="${g}, ${l}"><label for="h-${k}">${l}</label><input type="text" id="h-${k}" data-hex="${k}" value="${t[k]}" maxlength="7" spellcheck="false" autocomplete="off">${PAIRS[k] ? `<div class="warn" data-warn="${k}" hidden><span> </span><button data-fix="${k}">Sistema</button></div>` : ""}</div>`).join("")}</div>`).join("")}<h2>Tutta la tavolozza</h2><label class="sl" for="hue"><span>Gira le tinte</span><input id="hue" type="range" min="-180" max="180" value="0" data-shift="h"><output>0°</output></label><label class="sl" for="sat"><span>Intensità</span><input id="sat" type="range" min="-100" max="100" value="0" data-shift="s"><output>0</output></label><p class="soft">Nell’anteprima puoi toccare una casella per arrivare al suo colore.</p>`; },
  forme: () => { const t = T(); return `<h2>Forma delle caselle</h2><div class="seg">${Object.entries(STATES).map(([k, l]) => `<button data-slot="${k}" aria-pressed="${slot === k}">${l}</button>`).join("")}</div>${opts(Object.keys(SHAPES), S.look.shapes[slot], "data-shape", k => tile(slot, "A", 50, 50, { look: { ...S.look, shapes: { ...S.look.shapes, [slot]: k } } }, t, { style: type(S) }) + SHAPES[k].l)}<h2>Misure</h2>${slider("gap", "Spazio tra le caselle", 0, 12)}${slider("border", "Bordo delle vuote", 0, 6)}${slider("outline", "Contorno delle piene", 0, 6)}${slider("round", "Angoli dei pulsanti", 0, 24)}`; },
  carattere: () => `${opts(Object.keys(FONTS), S.look.font, "data-font", k => `<b style="font-family:'${k}',${FONTS[k]};font-weight:${S.look.weight}">Fiore</b>${k}`, "fonts")}<h2>Misure</h2>${slider("weight", "Peso", 400, 900)}${slider("letter", "Grandezza delle lettere", 36, 76)}<h2>Lettere</h2><div class="seg"><button data-lower="0" aria-pressed="${!S.look.lower}">MAIUSCOLE</button><button data-lower="1" aria-pressed="${S.look.lower}">minuscole</button></div>`,
  trame: () => `<h2>Sfondo della pagina</h2>${opts(Object.keys(TEX), S.look.bgTex, "data-bg", texSw("bgTex"))}${slider("bgAlpha", "Intensità", 0, 100)}${slider("bgSize", "Grandezza", 8, 200)}${moving()}<h2>Dentro le caselle</h2>${opts(Object.keys(TEX), S.look.tileTex, "data-tile", texSw("tileTex"))}${slider("tileAlpha", "Intensità", 0, 100)}${slider("tileSize", "Grandezza", 5, 70)}`,
  salva: () => { const mine = saved(); return `<h2>Il link del gioco con questo stile</h2><p id="link">${esc(link())}</p><div class="act"><button class="b" data-copy>Copia il link</button></div><h2>Le mie versioni</h2><div class="f"><input id="vname" aria-label="Nome della versione" placeholder="${esc(title())}" maxlength="60" value="${esc(draftName)}"><button class="b" data-save>Salva</button></div><p class="soft">Restano in questo browser. Per averle altrove usa il link.</p>${mine.length ? mine.map(v => `<div class="ver"><span>${mini(v.S, v.S[dark ? "dark" : "light"], 18)}</span><button data-open="${esc(v.id)}" style="text-align:left;min-height:44px;font-weight:500">${esc(v.name)}</button><button data-del="${esc(v.id)}" aria-label="Elimina ${esc(v.name)}" style="min-height:44px;text-decoration:underline">Elimina</button></div>`).join("") : "<p>Ancora nessuna versione salvata.</p>"}`; }
};
const body = () => {
  $("#tabs").innerHTML = Object.entries(TABS).map(([k, l]) => `<button role="tab" data-tab="${k}" aria-selected="${tab === k}">${l}</button>`).join("");
  $("#body").innerHTML = PANEL[tab](); if (tab === "colori") warnings(); if (tab === "condivisione") $("#msg").textContent = message();
};
const go = k => {
  const wasEnd = tab === "messaggi" && screen === "vinta"; tab = k; body();
  if (k === "messaggi") { screen = "vinta"; draw(); } else if (wasEnd) { screen = "gioco"; draw(); }
  $("#body").scrollTop = 0; const p = $("#panel"); if (innerWidth <= 860) { const y = p.offsetTop - $("#stage").offsetHeight; if (scrollY > y) scrollTo(0, y); } $(`[data-tab="${k}"]`).scrollIntoView({ block: "nearest", inline: "nearest" }); persist(); };
let sayT; const say = s => { const e = $("#say"); e.textContent = s; e.hidden = false; clearTimeout(sayT); sayT = setTimeout(() => e.hidden = true, 2600); };
const refocus = (sel) => $(sel)?.focus({ preventScroll: true });

// ---- partita
const isOver = () => guesses.includes(SECRET) || guesses.length > 5;
const show = m => { motion = m; draw(); };
const reveal = () => {
  clearTimeout(timer); flipping = true; show("reveal");
  timer = setTimeout(() => { flipping = false; show(guesses[guesses.length - 1] === SECRET ? "win" : ""); }, S.look.reveal === "nessuna" ? 0 : 1080 * 100 / S.look.speed);
};
const press = k => {
  if (screen !== "gioco" || flipping || isOver()) return;
  if (k === "INVIO") {
    if (cur.length < 5) { say("Servono cinque lettere"); return show("refuse"); }
    guesses.push(cur); cur = ""; return reveal();
  }
  if (k === "CANC") { cur = cur.slice(0, -1); return draw(); }
  if (cur.length < 5) { cur += k; show("last"); }
};
const demo = kind => { // fa vedere un’animazione nell’anteprima
  screen = kind === "win" ? "vinta" : "gioco"; if (kind === "win" && endShown === "persa") endShown = "3";
  if (kind === "win") return show("win");
  if (isOver() || !guesses.length) guesses = ["CARTE", "SOGNI"];
  if (kind === "reveal") return reveal();
  clearTimeout(timer); flipping = false; cur = cur || "FIO"; show(kind);
};

// ---- salvataggi
const store = l => localStorage.setItem(KEEPV, JSON.stringify(l));
const stored = () => { try { const l = JSON.parse(localStorage.getItem(KEEPV)); return Array.isArray(l) ? l : []; } catch (e) { return []; } };
const saved = () => stored().map(v => ({ id: String(v.id), name: String(v.name), S: Stili.fromQuery(String(v.q)) })).filter(v => v.S).reverse();
const save = () => {
  const name = draftName.trim() || title();
  try { store([...stored(), { id: "v" + Date.now(), name, q: Stili.toQuery(S) }]); draftName = ""; say(`Salvata: ${name}`); body(); refocus("#vname"); }
  catch (e) { say("Questo browser non salva: copia il link"); }
};
const copyLink = async () => { try { await navigator.clipboard.writeText(link()); say("Link copiato"); } catch (e) { tab = "salva"; body(); getSelection().selectAllChildren($("#link")); say("Copia il link selezionato"); } };

// ---- eventi
document.addEventListener("click", e => {
  const b = e.target.closest("button"); if (!b) return; const d = b.dataset;
  if (d.tab) { focusKey = ""; go(d.tab); refocus(`[data-tab="${d.tab}"]`); }
  else if (d.style) { change(s => { const { link, ends } = s.look; Object.assign(s, from(byId(d.style))); s.look.link = link; s.look.ends = ends; }); body(); refocus(`[data-style="${d.style}"]`); }
  else if (d.mode || b.id === "mode") { dark = d.mode ? d.mode === "1" : !dark; draw(); body(); persist(); if (d.mode) refocus(`[data-mode="${d.mode}"]`); }
  else if (d.slot) { slot = d.slot; body(); refocus(`[data-slot="${slot}"]`); }
  else if (d.shape) { change(s => { s.look.shapes[slot] = d.shape; }); body(); refocus(`[data-shape="${d.shape}"]`); }
  else if (d.font) { change(s => { s.look.font = d.font; }); body(); refocus(`[data-font="${d.font}"]`); }
  else if (d.move) { change(s => { s.look.bgMove = d.move === "1"; }); body(); refocus(`[data-move="${d.move}"]`); }
  else if (d.lower) { change(s => { s.look.lower = d.lower === "1"; }); body(); refocus(`[data-lower="${d.lower}"]`); }
  else if (d.bg || d.tile) { const k = d.bg ? "bgTex" : "tileTex"; change(s => { s.look[k] = d.bg || d.tile; }); body(); refocus(d.bg ? `[data-bg="${d.bg}"]` : `[data-tile="${d.tile}"]`); }
  else if (d.fix) { change(() => { T()[d.fix] = fix(T(), d.fix); }); body(); }
  else if (d.anim) { change(s => { s.look[d.anim] = d.name; }); demo(d.anim); body(); refocus(`[data-anim="${d.anim}"][data-name="${d.name}"]`); }
  else if (d.emoji) { change(s => { s.look.emoji = d.emoji; }); body(); refocus(`[data-emoji="${d.emoji}"]`); }
  else if ("endsReset" in d) { change(s => { s.look.ends = {}; }); body(); refocus("#end-1"); }
  else if (d.link) { change(s => { s.look.link = d.link; }); body(); refocus(`[data-link="${d.link}"]`); }
  else if ("save" in d) save();
  else if (d.del) { store(stored().filter(v => v.id !== d.del)); say("Versione eliminata"); body(); }
  else if (d.open) { const v = saved().find(x => x.id === d.open); if (v) { change(s => Object.assign(s, v.S)); body(); refocus(`[data-open="${d.open}"]`); say(`Aperta: ${v.name}`); } }
  else if ("copy" in d) copyLink();
  else if (d.key) press(d.key);
  else if ("again" in d) { guesses = []; cur = ""; draw(); }
  else if (d.go) { focusKey = d.go; go("colori"); const r = $(`[data-row="${d.go}"]`); if (innerWidth > 860) r.scrollIntoView({ block: "center" }); else scrollBy(0, r.getBoundingClientRect().top - $("#stage").offsetHeight - 60); $("#c-" + d.go).focus({ preventScroll: true }); }
  else if (b.id === "undo") step(past, next); else if (b.id === "redo") step(next, past);
  else if (b.id === "zoom") { const on = $("#stage").classList.toggle("big"); b.setAttribute("aria-pressed", on); b.textContent = on ? "Riduci" : "Ingrandisci"; }
});
const ownEmoji = el => { // tiene l’ultima emoji scritta, e la usa se le tre sono diverse
  const old = Stili.emojiOf(S.look.emoji), i = +el.dataset.em, others = [..."😀😃😄"].filter(x => !el.value.includes(x));
  const parts = Intl.Segmenter ? [...new Intl.Segmenter().segment(el.value)].map(x => x.segment) : [...el.value];
  const last = parts.filter(x => x !== old[i] && Stili.emojiOf(x + others[0] + others[1])).pop();
  const warn = s => { $("#emwarn").textContent = s; $("#emwarn").hidden = !s; };
  if (!last) return warn(parts.some(x => x.trim() && x !== old[i]) ? "Qui ci vuole un’emoji." : "");
  if (old.includes(last)) { el.value = old[i]; return warn(`${last} c’è già: servono tre emoji diverse.`); }
  warn(""); el.value = last; old[i] = last; change(s => { s.look.emoji = old.join(""); });
  document.querySelectorAll("[data-emoji]").forEach(b => b.setAttribute("aria-pressed", b.dataset.emoji === S.look.emoji));
};
let base = null;
document.addEventListener("input", e => {
  const el = e.target, d = el.dataset;
  if (d.col) { change(() => { T()[d.col] = el.value; }, d.col + dark); $("#h-" + d.col).value = el.value; warnings(); }
  else if (d.hex) { let v = el.value.trim(); if (v[0] !== "#") v = "#" + v; if (/^#[0-9a-f]{3}$/i.test(v) && e.inputType === "insertFromPaste") v = "#" + [...v.slice(1)].map(c => c + c).join(""); if (/^#[0-9a-f]{6}$/i.test(v)) { v = v.toLowerCase(); change(() => { T()[d.hex] = v; }, d.hex + dark); $("#c-" + d.hex).value = v; warnings(); } }
  else if (d.end) { const v = el.value.replace(/\s+/g, " ").trim(); endShown = d.end; screen = "vinta"; change(s => { if (v && v !== Stili.ENDS[d.end]) s.look.ends[d.end] = v; else delete s.look.ends[d.end]; }, "end" + d.end); $("[data-ends-reset]").disabled = !Object.keys(S.look.ends).length; }
  else if (d.em) { if (!e.isComposing) ownEmoji(el); }
  else if (d.num) { const n = +el.value; if (d.num === "speed") { clearTimeout(timer); flipping = false; } change(s => { s.look[d.num] = n; }, d.num); el.nextElementSibling.textContent = n; }
  else if (d.shift) { base = base || clone(T()); const h = +$("#hue").value, sat = +$("#sat").value; change(() => { const t = T(); for (const k of KEYS) { const [a, b, c] = hsl(base[k]); t[k] = hex((a + h + 360) % 360, Math.min(1, b * (1 + sat / 100)), c); } }, "shift"); el.nextElementSibling.textContent = el.value + (d.shift === "h" ? "°" : ""); warnings(); }
  else if (el.id === "vname") draftName = el.value;
});
document.addEventListener("change", e => { const d = e.target.dataset; if (d.num === "speed") demo("reveal"); else if (d.shift) { base = null; lastKey = ""; body(); refocus("#" + e.target.id); } else if (d.hex) e.target.value = T()[d.hex]; else if (d.end) e.target.value = Stili.endOf(S.look, d.end); else if (d.em) e.target.value = Stili.emojiOf(S.look.emoji)[d.em]; else if (e.target.id === "screen") { screen = e.target.value; draw(); } });
document.addEventListener("focusin", e => { const k = e.target.dataset.end; if (k) { endShown = k; screen = "vinta"; draw(); } });
document.addEventListener("keydown", e => {
  const typing = e.target.closest("input,textarea,select");
  if ((e.ctrlKey || e.metaKey) && e.key.toLowerCase() === "z" && !(typing && typing.type !== "range")) { e.preventDefault(); e.shiftKey ? step(next, past) : step(past, next); return; }
  if (typing || e.ctrlKey || e.metaKey || e.altKey) return;
  if (/^[a-z]$/i.test(e.key)) press(e.key.toUpperCase()); else if (e.key === "Backspace") press("CANC"); else if (e.key === "Enter" && !e.target.closest("button")) press("INVIO");
});

// ---- avvio
let kept = null; try { kept = localStorage.getItem(KEEP); } catch (e) {}
const asked = Stili.fromQuery(location.search) ? location.search : kept;
S = Stili.fromQuery(asked || "") || S; src = Stili.sources(S); dark = (Stili.themeOf(location.search) || Stili.themeOf(asked || "")) === "dark";
const hash = () => { if (location.hash === "#guida") go("guida"); };
draw(); body(); fit(); hash(); addEventListener("hashchange", hash);
new ResizeObserver(fit).observe($("#fit"));
})();
