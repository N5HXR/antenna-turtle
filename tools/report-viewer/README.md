# HTML report viewer asset

`viewer.js` is the source for the browser half of Antenna Turtle's portable
simulation report. It is bundled so an exported report never needs a network
connection, package manager, web server, or `file:` fetch.

The plotting workspace uses a custom Plotly.js build containing only the
Cartesian scatter and Smith-chart traces. Plotly.js and Three.js are both MIT
licensed, pinned in `package.json`, and bundled into the checked-in offline
runtime asset.

Every reported port provides Smith, S11 magnitude, positive return-loss, VSWR,
and resistance/reactance plots. Multiport reports additionally provide the
complete S-parameter matrix sweep.

OpenEMS conductor-current layers can use either their automatic layer maximum
or a fixed physical 0 dB reference. Applying the same fixed reference and dB
floor to two reports gives them directly comparable current colors. Fixed
reference is intentionally unavailable when one layer mixes incompatible
current units.

Current layers replace the ordinary visible model polygons. Their `OCCLUSION`
control retains a colorless metal depth pass so hidden current surfaces cannot
leak through conductor walls; disabling it intentionally restores the full
internal-current X-ray view. Closed solids also cull their winding-defined
inner-facing side, while open or hollow surface conductors remain two-sided.

Axis-aligned solid-conductor faces are retessellated on the retained shell
capture coordinates. `SURFACE DETAIL` can show those samples with smooth
interpolation or as discrete cells, avoiding a misleading single gradient over
long CAD triangles. The displayed cells reflect the report's retained capture
grid (and its sample budget), not necessarily every openEMS Yee cell. Oblique
faces fall back to their source triangulation.

Rebuild with `npm install && npm run build`. The dependency versions are pinned
in `package.json`; the checked-in bundle is a runtime asset, not a generated
simulation report. Three.js is MIT licensed; its license is retained beside the
bundle.

During viewer development, `npm run refresh -- REPORT.html` replaces only the
embedded viewer bundle in an existing report. It deliberately leaves the large,
compressed geometry and field-data JSON untouched, so visual changes can be
tested without rerunning openEMS or recompressing captures.

`npm test` checks both Poynting-vector math and Milestone 3 surface boundary
conditions. The latter covers one- and two-sided `n × delta-H` current,
normal-`D` free charge, complex magnitude, and RF phase reconstruction.

`npm run validate:surface -- REPORT.html` additionally reconstructs the solid
dipole fixture from its embedded geometry and shell captures. Pass `generic`
after the report path for an arbitrary triangulated model such as the Moxon
array; that profile checks geometry association plus finite, nonzero current
and charge without imposing a dipole-specific axial distribution.
