const sourceMarker = '<script type="text/plain" id="antenna-turtle-report-viewer-source">';
const dataMarker = '<script type="application/json" id="antenna-turtle-report-data">';

export function locateViewerSource(html) {
  const markedStart = html.indexOf(sourceMarker);
  if (markedStart >= 0) {
    const contentStart = markedStart + sourceMarker.length;
    const end = html.indexOf("</script>", contentStart);
    return end >= contentStart ? { contentStart, end } : null;
  }

  // Current portable reports put the executable viewer in the final inline
  // script immediately after the report-data script. Requiring both the data
  // marker and the standard document tail prevents an arbitrary HTML file's
  // final script from being mistaken for an Antenna Turtle viewer.
  const dataStart = html.indexOf(dataMarker);
  if (dataStart < 0) return null;
  const dataEnd = html.indexOf("</script>", dataStart + dataMarker.length);
  const scriptStart = html.lastIndexOf("<script>");
  const end = html.lastIndexOf("</script>");
  if (dataEnd < 0 || scriptStart <= dataEnd || end <= scriptStart) return null;
  if (!/^\s*<\/body>\s*<\/html>\s*$/i.test(html.slice(end + "</script>".length)))
    return null;
  return { contentStart: scriptStart + "<script>".length, end };
}
