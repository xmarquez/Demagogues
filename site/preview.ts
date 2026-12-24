// Preview the site while editing it. Open pages refresh a few seconds after you save. Stop with Ctrl+C.
//
//   quarto run site/preview.ts
//
// Used instead of `quarto preview`, which renders a page again every time you click to it. That is slow, can cancel the
// click, and fails when Dropbox has a file locked. This renders a copy outside Dropbox, only when something changes,
// and serves the result. It doesn't touch docs/. Options: --port 4200, --no-browser.
import { dirname, extname, join, resolve, sep } from "node:path";
import { fileURLToPath } from "node:url";

const site = dirname(fileURLToPath(import.meta.url));
const flag = Deno.args.indexOf("--port");
const port = flag >= 0 ? Number(Deno.args[flag + 1]) : 4200;
const work = Deno.makeTempDirSync({ prefix: "site-preview-" });
const build = join(work, "site"), pages = join(work, "pages");
Deno.mkdirSync(build);
Deno.writeTextFileSync(join(work, "Rprofile"), ""); // prepare.R doesn't need your own .Rprofile
const env = { SITE_DATA: join(dirname(site), "data"), R_PROFILE_USER: join(work, "Rprofile") };

// Everything in site/ except what rendering creates
const generated = /^(_site|site_libs|data|\.quarto|.+_files)$|\.html$/;
function sources(folder = "", found = new Map<string, string>()) {
  for (const entry of Deno.readDirSync(join(site, folder))) {
    if (!folder && generated.test(entry.name)) continue;
    const name = join(folder, entry.name);
    if (entry.isDirectory) sources(name, found);
    else {
      const info = Deno.statSync(join(site, name));
      found.set(name, `${info.mtime?.getTime()} ${info.size}`);
    }
  }
  return found;
}

let known = new Map<string, string>();
function sync() {
  const now = sources();
  const changed = [...now.keys()].filter((name) => now.get(name) !== known.get(name));
  const removed = [...known.keys()].filter((name) => !now.has(name));
  for (const name of changed) {
    Deno.mkdirSync(dirname(join(build, name)), { recursive: true });
    Deno.copyFileSync(join(site, name), join(build, name));
  }
  for (const name of removed) Deno.removeSync(join(build, name));
  const added = changed.some((name) => !known.has(name));
  known = now;
  return { files: [...changed, ...removed], structure: added || removed.length > 0 };
}

function copy(from: string, to: string) {
  Deno.mkdirSync(to, { recursive: true });
  for (const entry of Deno.readDirSync(from)) {
    const a = join(from, entry.name), b = join(to, entry.name);
    if (entry.isDirectory) copy(a, b);
    else Deno.copyFileSync(a, b);
  }
}

let version = 0;
async function render(targets: string[]) {
  for (const target of targets) {
    const { success } = await new Deno.Command("quarto", { args: ["render", target], cwd: build, env }).spawn().status;
    if (!success) return console.error("\nThat didn't render, so the last good version is still showing. See the message above.\n");
  }
  copy(join(build, "_site"), pages);
  version++;
  console.log(`\nReady at http://localhost:${port}/\n`);
}

const types: Record<string, string> = {
  ".html": "text/html; charset=utf-8", ".js": "text/javascript; charset=utf-8", ".css": "text/css; charset=utf-8",
  ".json": "application/json", ".svg": "image/svg+xml", ".png": "image/png", ".woff": "font/woff", ".woff2": "font/woff2",
};
const refresh = () => `<script>setInterval(async () => {
  try { if (await (await fetch("/__version")).text() !== "${version}") location.reload(); } catch { /* preview stopped */ }
}, 1000);</script>`;

function serve(request: Request) {
  const path = decodeURIComponent(new URL(request.url).pathname);
  const headers = { "cache-control": "no-store" };
  if (path === "/__version") return new Response(String(version), { headers });
  const file = resolve(join(pages, path.endsWith("/") ? path + "index.html" : path));
  if (!file.startsWith(pages + sep)) return new Response("Not found", { status: 404 });
  try {
    const type = types[extname(file)] ?? "application/octet-stream";
    const body = extname(file) === ".html"
      ? Deno.readTextFileSync(file).replace(/<\/body>/, () => refresh() + "</body>")
      : Deno.readFileSync(file);
    return new Response(body, { headers: { ...headers, "content-type": type } });
  } catch {
    return new Response("Not found", { status: 404 });
  }
}

sync();
await render(["."]);
if (!version) Deno.exit(1);
Deno.serve({ port, hostname: "127.0.0.1", onListen() {} }, serve);
try {
  Deno.serve({ port, hostname: "::1", onListen() {} }, serve);
} catch { /* no IPv6 on this computer */ }
if (!Deno.args.includes("--no-browser")) {
  const url = `http://localhost:${port}/`;
  const open = { windows: ["cmd", "/c", "start", url], darwin: ["open", url] }[Deno.build.os as string] ?? ["xdg-open", url];
  try {
    new Deno.Command(open[0], { args: open.slice(1) }).spawn();
  } catch { /* open the address by hand */ }
}

while (true) {
  await new Promise((done) => setTimeout(done, 500));
  try {
    const { files, structure } = sync();
    if (!files.length) continue;
    console.log(`\nChanged: ${files.join(", ")}`);
    // A change to one page only needs that page. Anything else can affect them all.
    await render(!structure && files.every((name) => /^[^\\/]+\.qmd$/.test(name)) ? files : ["."]);
  } catch (error) {
    console.error(`Waiting for a file: ${(error as Error).message}`); // still being saved; try again
  }
}
