// Capturas de Numora con Chrome sin ventana (DevTools Protocol), todo local.
// Uso: node shot.mjs capturas/<pasos>.json   ({{GUIA}} en el json = esta carpeta)
// pasos.json: { url, w, h, out, firstWait?, scale?, steps: [{ name?, js?, wait?, clip?, pad?, maxh?, w?, h?, mobile?, tab? }] }
//   js: se evalúa en la página (puede ser async); wait: ms después; clip: selector CSS
//   (sin clip = ventana visible). name: guarda <out>/<name>.png
//   El puerto de Numora es el de «url», arriba del json.
// Chrome: la variable de entorno CHROME o la primera ruta de CANDIDATOS que exista.
import { spawn } from "node:child_process";
import { writeFileSync, readFileSync, mkdirSync, existsSync } from "node:fs";
import { tmpdir } from "node:os";
import { dirname } from "node:path";
import { fileURLToPath } from "node:url";

const CANDIDATOS = ["C:/Program Files/Google/Chrome/Application/chrome.exe",
  "/opt/pw-browsers/chromium-1194/chrome-linux/chrome", "/usr/bin/google-chrome", "/usr/bin/chromium"];
const CHROME = process.env.CHROME || CANDIDATOS.find(p => existsSync(p));
if (!CHROME) { console.error("No encuentro Chrome: pon su ruta en la variable CHROME."); process.exit(1); }

const GUIA = dirname(fileURLToPath(import.meta.url)).split("\\").join("/");
const cfg = JSON.parse(readFileSync(process.argv[2], "utf8").split("{{GUIA}}").join(GUIA));
const PORT = 9345;
try { await fetch(`http://127.0.0.1:${PORT}/json/version`); console.error(`El puerto ${PORT} ya lo usa otro Chrome (¿una captura anterior que no terminó?). Ciérralo y repite.`); process.exit(1); } catch (e) {}
const chrome = spawn(CHROME, [
  "--headless=new", `--remote-debugging-port=${PORT}`, `--user-data-dir=${tmpdir()}/numora-guia-chr`,
  ...(process.platform === "linux" ? ["--no-sandbox"] : []),
  "--disable-background-networking", "--disable-component-update", "--disable-sync",
  "--hide-scrollbars", "--no-first-run", "--no-default-browser-check", "--lang=es-ES", "about:blank"], { stdio: "ignore" });
process.on("exit", () => { try { chrome.kill(); } catch (e) {} });
process.on("unhandledRejection", e => { console.error("ERROR", e?.message || e); process.exit(1); });
const sleep = ms => new Promise(r => setTimeout(r, ms));

let targets;
for (let i = 0; i < 50; i++) {
  try { targets = await (await fetch(`http://127.0.0.1:${PORT}/json/list`)).json(); if (targets.length) break; } catch (e) {}
  await sleep(200);
}
const page = targets.find(t => t.type === "page");
let ws, id = 0; const pend = new Map();
const connect = async url => { ws = new WebSocket(url); await new Promise(r => ws.addEventListener("open", r));
  ws.addEventListener("message", ev => { const m = JSON.parse(ev.data); if (m.id && pend.has(m.id)) { pend.get(m.id)(m); pend.delete(m.id); } }); };
await connect(page.webSocketDebuggerUrl);
const send = (method, params = {}) => new Promise((r, no) => { const i = ++id; pend.set(i, r); ws.send(JSON.stringify({ id: i, method, params }));
  setTimeout(() => { if (pend.has(i)) { pend.delete(i); no(new Error(`${method}: sin respuesta de Chrome en 2 min`)); } }, 120000); });
const evalJs = async js => {
  const r = await send("Runtime.evaluate", { expression: `(async () => { ${js} })()`, awaitPromise: true, returnByValue: true });
  if (r.result?.exceptionDetails) return "ERROR " + JSON.stringify(r.result.exceptionDetails.exception?.description || r.result.exceptionDetails.text);
  return r.result?.result?.value;
};
const size = async (w, h, mobile = false) => send("Emulation.setDeviceMetricsOverride",
  { width: w, height: h, deviceScaleFactor: cfg.scale || 1.5, mobile });

mkdirSync(cfg.out, { recursive: true });
await send("Page.enable"); await send("Runtime.enable");
await size(cfg.w, cfg.h);
await send("Page.navigate", { url: cfg.url });
await sleep(cfg.firstWait || 8000);
let fallos = 0;
for (const s of cfg.steps) {
  if (s.tab) {
    const u = await evalJs(s.tab); console.log("[tab]", u);
    const t = await (await fetch(`http://127.0.0.1:${PORT}/json/new?about:blank`, { method: "PUT" })).json();
    await connect(t.webSocketDebuggerUrl); await send("Page.enable"); await send("Runtime.enable");
    if (s.w) await size(s.w, s.h || cfg.h, !!s.mobile);
    await send("Page.navigate", { url: u });
  }
  if (s.w) await size(s.w, s.h || cfg.h, !!s.mobile);
  if (s.js) {
    const v = await evalJs(s.js);
    if (v !== undefined) console.log(`[${s.name || "js"}]`, typeof v === "string" ? v : JSON.stringify(v));
    if (typeof v === "string" && /^(sin |ERROR)/.test(v)) fallos++;
  }
  if (s.wait) await sleep(s.wait);
  if (!s.name) continue;
  let clip;
  if (s.clip) {
    const r = await evalJs(`const e = document.querySelector(${JSON.stringify(s.clip)}); if (!e) return null; e.scrollIntoView({block: "start"}); await new Promise(r => setTimeout(r, 400)); const b = e.getBoundingClientRect(); return {x: b.left + scrollX, y: b.top + scrollY, w: b.width, h: b.height};`);
    if (!r || typeof r !== "object") { console.log(`[${s.name}] sin elemento ${s.clip}`); fallos++; continue; }
    if (!(r.w > 0 && r.h > 0)) { console.log(`[${s.name}] sin tamaño ${s.clip} (¿oculto?)`); fallos++; continue; }
    const p = s.pad ?? 8;
    clip = { x: Math.max(0, r.x - p), y: Math.max(0, r.y - p), width: r.w + 2 * p, height: Math.min(r.h + 2 * p, s.maxh || 5000), scale: 1 };
  }
  const shot = await send("Page.captureScreenshot", { format: "png", captureBeyondViewport: !!clip, ...(clip ? { clip } : {}) });
  if (!shot.result?.data) { console.log(`[${s.name}] sin captura: ${JSON.stringify(shot.error || shot).slice(0, 200)}`); fallos++; continue; }
  writeFileSync(`${cfg.out}/${s.name}.png`, Buffer.from(shot.result.data, "base64"));
  console.log(`[${s.name}] ok`);
}
ws.close(); chrome.kill();
if (fallos) console.log(`${fallos} paso(s) con «sin …» o ERROR: revisa la salida.`);
process.exit(fallos ? 1 : 0);
