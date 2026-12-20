# FEM backend plan

## Goal

Add an open-source, scriptable FEM backend so Antenna Turtle can run experiments with oblique, curved, and otherwise difficult 3D geometry. The motivation is to reduce sensitivity to the orientation of material interfaces and conductors on a Cartesian FDTD grid. Users should describe the antenna, feed, materials, and requested measurements in Turtle and regenerate the mesh as the geometry changes.

Keep openEMS and NEC2C available for their existing workflows and for comparisons. The FEM path should run from a script without a GUI, MATLAB, or a commercial solver. [Existing solid-geometry design](OPENEMS-SOLID-DESIGN.md)

## Solver candidates

| Candidate | Role |
| --- | --- |
| **EMerge** | First prototype for automated meshing. Its Python API wraps OpenCASCADE geometry and Gmsh meshing and provides thin-conductor boundaries, lumped and wave ports, and near- and far-field readouts. Verify curved mesh support end to end before relying on it. [EMerge features](https://www.emerge-software.com/features) |
| **Palace + Gmsh** | Alternative for a solver that consumes a prepared mesh. Palace documents high-order curved mesh support and adaptive refinement. Gmsh can generate curved elements from CAD. Turtle would need a scripted export that carries material and boundary tags into the solver configuration. [Palace model input](https://awslabs.github.io/palace/stable/guide/model/) · [Gmsh manual](https://gmsh.info/doc/texinfo/) |
| **OpenParEM3D** | Another candidate once tagged mesh export exists. It accepts an external mesh and provides adaptive refinement, modal ports, S-parameters, and antenna results. [OpenParEM3D user manual](https://openparem.org/wp-content/uploads/2025/05/OpenParEM3D_Users_Manual.pdf) |

## Geometry and meshing

Start from the existing physical scene and preserve separate representations for volumes, conducting sheets, and feed regions. Use a CAD representation of supported Turtle primitives and operations where possible. The current solid scene uses Manifold. If the available export is already tessellated, record its surface resolution and treat faceting as a separate source of error. A higher-order solver basis alone cannot recover curvature lost in export.

The backend adapter should generate the surrounding air domain, partition touching material regions as required, assign physical tags, and invoke the mesher. Keep those steps reproducible from the scene. Preserve intentional gaps and electrical connections, including a thin sheet meeting a feed. Provide local mesh controls for genuinely small features before considering finer resolution across the entire domain. Retain the generated mesh and port and material assignments when a run fails so the user can inspect what was built. [Turtle scene model](OPENEMS-SOLID-DESIGN.md) · [Gmsh geometry and mesh API](https://gmsh.info/doc/cookbook/)

## First experiments

1. **Rotate the existing patch.** Use the [openEMS patch example](../examples/openems-patch.rkt) as the overlap fixture. Solve the aligned model and an oblique copy in free space. Rotate the feed, probes, and pattern basis with the antenna. Keep the outer boundary equivalent, for example with a spherical air domain or by co-rotating the full domain. Compare complex S₁₁, selected E/H samples, and both far-field components in antenna-local coordinates across mesh refinements. The aligned openEMS result provides a cross-check with matched feed and reference-plane conventions.
2. **Repeat on a curved model.** Use a simple cylindrical or spherical fixture with a documented reference. Compare finer planar surface facets with curved elements where the solver supports them. Track surface approximation and field discretization separately so refinement of one cannot mask error in the other.
3. **Regenerate meshes during a parameter sweep.** Use the [two-port microstrip example](../examples/openems-two-port-microstrip.rkt) or a similar two-port fixture with a variable gap. Check that each geometry produces a valid mesh and that both port assignments survive the change. Record meshing and solve time separately.

## First integration milestone

Expose one opt-in backend for the rotated patch case. Return complex S-parameters and enough complex field data to reuse Turtle's existing plots. Keep mesh size and order, solver version, port reference impedance and phase reference, field units, and convergence settings with the run. Use Turtle's peak `exp(+jωt)` convention at the result boundary and record any conversion. Compare phase in a consistent reference frame before assessing polarization or Poynting vectors. [Turtle polarization convention](POLARIZATION-CONVENTION.md)

The milestone is complete when the aligned and oblique cases run from the same script, regenerate meshes without manual repair, and converge toward the same antenna-local measurements at a tolerance documented for that fixture. Use the curved and variable-gap experiments to decide how broadly to extend the geometry adapter.
