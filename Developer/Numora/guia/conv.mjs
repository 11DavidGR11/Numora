// PNG -> WebP (ancho máximo 1600 px, calidad 0,86) con Chrome sin ventana.
// Uso: node conv.mjs <dir> a.png b.png ...   (Chrome: variable CHROME o las rutas de CANDIDATOS)
import { spawn } from "node:child_process";
import { readFileSync, writeFileSync, existsSync } from "node:fs";
import { tmpdir } from "node:os";
const CANDIDATOS = ["C:/Program Files/Google/Chrome/Application/chrome.exe",
  "/opt/pw-browsers/chromium-1194/chrome-linux/chrome", "/usr/bin/google-chrome", "/usr/bin/chromium"];
const CHROME = process.env.CHROME || CANDIDATOS.find(p => existsSync(p));
if (!CHROME) { console.error("No encuentro Chrome: pon su ruta en la variable CHROME."); process.exit(1); }
const [dir, ...files] = process.argv.slice(2);
const PORT = 9346;
try { await fetch(`http://127.0.0.1:${PORT}/json/version`); console.error(`El puerto ${PORT} ya lo usa otro Chrome (¿una captura anterior que no terminó?). Ciérralo y repite.`); process.exit(1); } catch (e) {}
const chrome = spawn(CHROME, ["--headless=new", `--remote-debugging-port=${PORT}`,
  `--user-data-dir=${tmpdir()}/numora-guia-chr2`, ...(process.platform === "linux" ? ["--no-sandbox"] : []),
  "--disable-background-networking", "--disable-component-update", "--no-first-run", "about:blank"], { stdio: "ignore" });
process.on("exit", () => { try { chrome.kill(); } catch (e) {} });
process.on("unhandledRejection", e => { console.error("ERROR", e?.message || e); process.exit(1); });
const sleep = ms => new Promise(r => setTimeout(r, ms));
let t; for (let i = 0; i < 50; i++) { try { t = (await (await fetch(`http://127.0.0.1:${PORT}/json/list`)).json()).find(x => x.type === "page"); if (t) break; } catch (e) {} await sleep(200); }
const ws = new WebSocket(t.webSocketDebuggerUrl); await new Promise(r => ws.addEventListener("open", r));
let id = 0; const pend = new Map();
ws.addEventListener("message", ev => { const m = JSON.parse(ev.data); if (pend.has(m.id)) { pend.get(m.id)(m); pend.delete(m.id); } });
const send = (method, params) => new Promise(r => { const i = ++id; pend.set(i, r); ws.send(JSON.stringify({ id: i, method, params })); });
for (const f of files) {
  const b64 = readFileSync(`${dir}/${f}`).toString("base64");
  const js = `(async () => { const im = new Image(); im.src = "data:image/png;base64,${b64}"; await im.decode();
    const k = Math.min(1, 1600 / im.naturalWidth); const c = document.createElement("canvas");
    c.width = Math.round(im.naturalWidth * k); c.height = Math.round(im.naturalHeight * k);
    const x = c.getContext("2d"); x.imageSmoothingQuality = "high"; x.drawImage(im, 0, 0, c.width, c.height);
    return [c.width, c.height, c.toDataURL("image/webp", 0.86)]; })()`;
  const r = await send("Runtime.evaluate", { expression: js, awaitPromise: true, returnByValue: true });
  const [w, h, url] = r.result.result.value;
  const out = f.replace(/[.]png$/, ".webp");
  writeFileSync(`${dir}/${out}`, Buffer.from(url.split(",")[1], "base64"));
  console.log(out, w, h);
}
ws.close(); chrome.kill(); process.exit(0);
