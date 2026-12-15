// Run from the repository root: node tests/check-masterclass-webr.mjs [docs-dir] [report.json]
// No npm dependencies. Requires Chrome/Chromium, internet for webR packages, and a local render.
// The iframe loads the unmodified lesson. Use its Quarto Live evaluator, shared R session
// and cell time limits. No user browser, remote registry or uploaded participant data.
import { createServer } from "node:http";
import { spawn } from "node:child_process";
import { readFile, realpath, mkdtemp, rm, writeFile } from "node:fs/promises";
import { resolve, extname, sep, join } from "node:path";
import { tmpdir } from "node:os";
import { createInterface } from "node:readline";
import { createHash } from "node:crypto";

const docs = await realpath(process.argv[2] || "docs");
const page = "sleep-europe-masterclass.html";
const fixture = new URL("fixtures/masterclass/schema3-cycle-metrics.csv", import.meta.url);
const expectedSHA = "1ded4b274407dae9111f3103ae86797760bf7437";
const cells = [];

// Runs inside Chromium. Only operational checks use JS; the numerical comparisons run in R.
async function exercise(sha) {
  const report = (event, data) => console.error("MC-WEBR " + JSON.stringify({event, data}));
  const check = (v, message) => { if (!v) throw new Error(message); };
  try {
    const frame = document.querySelector("iframe");
    const wait = () => new Promise(resolve => setTimeout(resolve, 200));
    while (!frame.contentWindow._ojs?.ojsConnector?.mainModule ||
           !frame.contentDocument.querySelector('script[type="webr-15-contents"]')) await wait();
    const doc = frame.contentDocument;
    const decode = el => JSON.parse(new TextDecoder().decode(
      Uint8Array.from(atob(el.textContent.trim()), c => c.charCodeAt(0))));
    const cfg = decode(doc.querySelector('script[type="webr-data"]'));
    const vfs = decode(doc.querySelector('script[type="vfs-file"]'));
    const zip = "data/masterclass/melidos-iztech-teaching.zip";
    check(vfs.length === 1 && vfs[0] === zip && cfg.packages.pkgs.includes("glcdp"),
          "The rendered lesson must preload glcdp and only the teaching ZIP.");
    const runtime = frame.contentWindow._ojs.ojsConnector.mainModule;
    let backend;
    while (!backend) {
      try { backend = await runtime.value("webROjs"); }
      catch (err) { if (!/not defined|undefined variable/i.test(err.message)) throw err; await wait(); }
    }
    const r = await backend.webRPromise;
    const version = await r.evalRString('paste(R.version.string, R.version$platform, "LightLogR",packageVersion("LightLogR"),"glcdp",packageVersion("glcdp"))');
    await r.evalRVoid('stopifnot(packageVersion("glcdp") >= "1.3.0"); options(glcdp.registry_url = "/unused-registry-for-local-test.json")');
    report("runtime", {version, engine:cfg.options.baseUrl, repositories:cfg.packages.repos, resources:vfs});
    const blocks = [...doc.querySelectorAll('script[type^="webr-"][type$="-contents"]')];
    check(blocks.length === 15, "Expected 15 exercise cells.");
    for (const el of blocks) {
      const {code, attr} = decode(el);
      const start = performance.now();
      const output = await backend.process({code, options:{envir:"global", id:el.type, ...attr}}, {});
      const error = output.querySelector(".callout-important");
      check(!error, attr.label + ": " + error?.textContent);
      const figures = output.querySelectorAll(".cell-output-display img,.cell-output-display canvas").length;
      const tables = output.querySelectorAll("table.gt_table").length;
      if (["mc-inspect","mc-window","mc-clean","mc-plot","mc-sleep-join","mc-sleep-compare"].includes(attr.label))
        check(figures > 0, "Missing figure: " + attr.label);
      if (["mc-metrics","mc-sleep-metrics"].includes(attr.label))
        check(tables === 1, "Missing result table: " + attr.label);
      if (attr.label === "mc-glc-open")
        check(output.textContent.includes("4.0.0") && output.textContent.includes(sha), "Cell 8 did not display schema and commit.");
      const notice = {};
      if (["mc-glc-read","mc-sleep-diary","mc-sleep-join"].includes(attr.label)) {
        notice.subsetNoticeVisible = /local package is a partial data subset|unavailable datasets?:/i.test(output.textContent);
        check(!notice.subsetNoticeVisible, "Unexpected participant-list notice in " + attr.label);
      }
      if (attr.label === "mc-sleep-diary") {
        const first = output.querySelector(".cell-output-stdout,.cell-output-stderr,.callout");
        notice.diaryPreviewFirst = Boolean(first?.matches(".cell-output-stdout") &&
          ["sleepprep","wake","IZTECH_S011"].every(s => first.textContent.includes(s)));
        check(notice.diaryPreviewFirst, "Cell 11 should present the diary rows first.");
      }
      report("cell", {label:attr.label, seconds:+((performance.now()-start)/1000).toFixed(2), figures, tables, ...notice});
    }
    const baseline = await fetch("/__cycle-reference.csv");
    check(baseline.ok, "Cannot load regression reference.");
    await r.FS.writeFile("expected-cycles.csv", new Uint8Array(await baseline.arrayBuffer()));
    const result = await r.evalRString(`
      stopifnot(package$source_type == "local", package$commit == "${sha}",
        package$schema_version == "4.0.0", isTRUE(package$verified),
        nrow(glc_light) == 69120L, sum(!is.na(glc_light$MEDI)) == 58830L,
        nrow(diary) == 8L, nrow(wear) == 9L, nrow(cycles) == 14L, nrow(cycle_light) == 60660L,
        identical(diary$Date, as.Date(diary$wake, tz = "Europe/Istanbul")))
      for (v in c(diary[c("sleepprep","wake")],wear[c("start","end")]))
        stopifnot(inherits(v,"POSIXct"), identical(attr(v,"tzone"),"Europe/Istanbul"))
      prior <- read.csv("expected-cycles.csv")
      current <- as.data.frame(cycle_metrics)
      stopifnot(identical(names(prior), names(current)), nrow(prior) == 7L)
      for(n in names(prior)) if(is.numeric(prior[[n]])) {
        stopifnot(isTRUE(all.equal(prior[[n]],current[[n]],tolerance=1e-12)))
      } else stopifnot(identical(prior[[n]],as.character(current[[n]])))
      "All seven cycle rows and all columns match the previous lesson."
    `);
    const anchor = doc.querySelector('a[download="sleep-europe-masterclass-glcdp-local.qmd"]');
    const source = await fetch(anchor.href);
    check(source.ok && (await source.text()).startsWith("---\n"), "Companion download returned HTML, not Quarto source.");
    report("pass", result);
  } catch (e) { report("fail", e.message || String(e)); }
}

const mime = {".html":"text/html",".css":"text/css",".js":"text/javascript",".json":"application/json",
  ".woff2":"font/woff2",".png":"image/png",".svg":"image/svg+xml",".webp":"image/webp",".qmd":"text/plain"};
const server = createServer(async (req,res) => {
  try {
    if (!["GET","HEAD"].includes(req.method)) {res.writeHead(405).end();return;}
    const url = decodeURIComponent(new URL(req.url,"http://127.0.0.1").pathname);
    if (url === "/__run") {
      res.setHeader("Content-Type","text/html; charset=utf-8");
      res.end('<!doctype html><iframe src="/'+page+'"></iframe><script type="module">('+exercise.toString()+')('+JSON.stringify(expectedSHA)+')</script>');return;
    }
    if (url === "/__cycle-reference.csv") {res.end(await readFile(fixture));return;}
    const path = await realpath(resolve(docs,"."+url));
    if (!path.startsWith(docs+sep)) {res.writeHead(403).end();return;}
    res.setHeader("Content-Type",mime[extname(path)] || "application/octet-stream");
    // The voluntary third-party Explorer and survey are outside the executable lesson.
    if(url === "/"+page) res.setHeader("Content-Security-Policy","frame-src 'none'; form-action 'none'");
    res.end(await readFile(path));
  } catch { res.writeHead(404).end(); }
});
const profile = await mkdtemp(join(tmpdir(),"masterclass-webr-test-"));
let chrome, timer, version, result;
try {
  await new Promise((ok,fail)=>{server.once("error",fail);server.listen(0,"127.0.0.1",ok);});
  const bin = process.env.CHROME_BIN || (process.platform === "darwin" ?
    "/Applications/Google Chrome.app/Contents/MacOS/Google Chrome" : "chromium");
  chrome = spawn(bin,["--headless","--disable-extensions","--no-first-run","--disable-background-networking",
    "--enable-logging=stderr","--log-level=0","--user-data-dir="+profile,
    "http://127.0.0.1:"+server.address().port+"/__run"],{stdio:["ignore","ignore","pipe"]});
  timer = setTimeout(()=>chrome.kill("SIGTERM"), 420000);
  createInterface({input:chrome.stderr}).on("line",line=>{
    const m=line.match(/MC-WEBR (\{.*\})", source:/);
    if (!m) return;
    const {event,data} = JSON.parse(m[1]);
    console.log(event, data);
    if(event === "runtime") version=data;
    if(event === "cell") cells.push(data);
    if(event === "pass" || event === "fail") {if(event==="pass") result=data; chrome.kill("SIGTERM");}
  });
  await new Promise((ok,fail)=>{chrome.once("close",ok);chrome.once("error",fail);});
  if (!result || cells.length!==15) throw new Error("Local Quarto Live test did not pass all 15 cells.");
  if (process.argv[3]) await writeFile(process.argv[3],JSON.stringify({
    status:"Local render only; not deployed",checked_utc:new Date().toISOString(),data_revision:expectedSHA,
    html_sha256:createHash("sha256").update(await readFile(join(docs,page))).digest("hex"),
    runtime:version,cells,comparison:result
  },null,2)+"\n");
} finally {
  clearTimeout(timer);
  server.close();
  await rm(profile,{recursive:true,force:true}); // Only this test's newly created, private Chrome profile.
}
