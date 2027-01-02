// Starts the app of this folder (or of PP_APP_DIR) on a free local port and opens it in Chromium.
// RSCRIPT names the Rscript program when it is not on the PATH.
const { spawn } = require("node:child_process");
const http = require("node:http");
const net = require("node:net");
const path = require("node:path");

const root = path.resolve(__dirname, "..", "..");
const appDir = path.resolve(process.env.PP_APP_DIR || root);

const freePort = () => new Promise((resolve, reject) => {
  const probe = net.createServer();
  probe.once("error", reject);
  probe.listen(0, "127.0.0.1", () => { const { port } = probe.address(); probe.close(() => resolve(port)); });
});

const answers = (url) => new Promise((resolve) => {
  const request = http.get(url, (response) => { response.resume(); resolve(response.statusCode === 200); });
  request.on("error", () => resolve(false));
  request.setTimeout(2000, () => { request.destroy(); resolve(false); });
});

async function startApp() {
  const port = await freePort();
  const server = spawn(process.env.RSCRIPT || "Rscript",
    ["--vanilla", "-e", `shiny::runApp(${JSON.stringify(appDir)}, host = "127.0.0.1", port = ${port}, launch.browser = FALSE)`],
    { cwd: appDir, stdio: ["ignore", "pipe", "pipe"], env: { ...process.env, OPENBLAS_NUM_THREADS: "1" } });
  const log = [];
  let ended = null;
  for (const stream of [server.stdout, server.stderr]) stream.on("data", (text) => log.push(String(text)));
  // The server never outlives the tests, also after an error or Ctrl+C.
  const kill = () => { if (!ended) server.kill("SIGKILL"); };
  process.once("exit", kill);
  for (const signal of ["SIGINT", "SIGTERM"]) process.once(signal, () => process.exit(130));
  server.on("error", (error) => { ended = error.message; });
  server.on("exit", (code) => { ended = ended || `exit code ${code}`; });
  const stop = () => new Promise((resolve) => {
    if (ended) return resolve();
    server.once("exit", resolve);
    server.kill("SIGTERM");
    setTimeout(() => server.kill("SIGKILL"), 3000).unref();
  });
  const url = `http://127.0.0.1:${port}/`;
  for (const until = Date.now() + 60000; !(await answers(url));) {
    if (ended) throw new Error(`The app did not start (${ended}).\n${log.join("")}`);
    if (Date.now() > until) { await stop(); throw new Error(`The app did not answer within 60 seconds.\n${log.join("")}`); }
    await new Promise((resolve) => setTimeout(resolve, 200));
  }
  return { url, stop, log: () => log.join(""), appDir };
}

module.exports = { root, startApp };
