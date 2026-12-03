import { readFile, rename, writeFile } from "node:fs/promises";
import { dirname, join, resolve } from "node:path";
import { fileURLToPath } from "node:url";
import { locateViewerSource } from "./refresh-report-locator.js";

const report = process.argv[2];
if (!report) {
  console.error("usage: npm run refresh -- REPORT.html");
  process.exit(2);
}

const destination = resolve(report);
const scriptDirectory = dirname(fileURLToPath(import.meta.url));
const bundle = resolve(scriptDirectory,
  "../../antenna-turtle/private/report-assets/viewer.bundle.js");
const [html, viewer] = await Promise.all([
  readFile(destination, "utf8"),
  readFile(bundle, "utf8"),
]);
const range = locateViewerSource(html);
if (!range)
  throw new Error(`${destination} is not an Antenna Turtle HTML report`);
const { contentStart, end } = range;
const temporary = join(dirname(destination), `.${process.pid}.viewer-refresh.html`);
await writeFile(temporary,
  html.slice(0, contentStart) + viewer + html.slice(end));
await rename(temporary, destination);
console.log(`refreshed viewer in ${destination}`);
