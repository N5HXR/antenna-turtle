import assert from "node:assert/strict";
import { locateViewerSource } from "./refresh-report-locator.js";

const marked = '<html><script type="text/plain" id="antenna-turtle-report-viewer-source">old</script></html>';
let range = locateViewerSource(marked);
assert.equal(marked.slice(range.contentStart, range.end), "old");

const current = '<html><script type="application/json" id="antenna-turtle-report-data">{}</script><script>old viewer</script></body></html>';
range = locateViewerSource(current);
assert.equal(current.slice(range.contentStart, range.end), "old viewer");

assert.equal(locateViewerSource("<html><script>unrelated</script></body></html>"), null);
assert.equal(locateViewerSource(
  '<html><script type="application/json" id="antenna-turtle-report-data">{}</script><script>viewer</script><p>unexpected</p></body></html>'), null);

console.log("report refresh locator tests passed");
