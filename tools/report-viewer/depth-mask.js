import * as THREE from "three";

export function createMetalDepthMask(geometry, name = "") {
  const material = new THREE.MeshBasicMaterial({
    colorWrite: false,
    depthTest: true,
    depthWrite: true,
    side: THREE.DoubleSide,
    // Put the invisible occluder just behind its colored current surface. This
    // avoids coplanar depth disagreement after capture-grid retessellation,
    // without pulling hidden inner surfaces toward the camera.
    polygonOffset: true,
    polygonOffsetFactor: 1,
    polygonOffsetUnits: 1,
  });
  const mask = new THREE.Mesh(geometry, material);
  mask.name = name ? `${name} depth mask` : "metal depth mask";
  mask.renderOrder = -100;
  return mask;
}

export function conductorSurfaceSide(form, positions) {
  if (form !== "solid") return THREE.DoubleSide;
  let minimum = [Infinity, Infinity, Infinity];
  let maximum = [-Infinity, -Infinity, -Infinity];
  for (let offset = 0; offset < positions.length; offset += 3)
    for (let axis = 0; axis < 3; ++axis) {
      minimum[axis] = Math.min(minimum[axis], positions[offset + axis]);
      maximum[axis] = Math.max(maximum[axis], positions[offset + axis]);
    }
  const center = minimum.map((value, axis) => (value + maximum[axis]) / 2);
  let volume6 = 0;
  for (let offset = 0; offset < positions.length; offset += 9) {
    const points = [0, 3, 6].map(delta => [0, 1, 2].map(axis =>
      positions[offset + delta + axis] - center[axis]));
    const [a, b, c] = points;
    volume6 += a[0] * (b[1] * c[2] - b[2] * c[1])
      + a[1] * (b[2] * c[0] - b[0] * c[2])
      + a[2] * (b[0] * c[1] - b[1] * c[0]);
  }
  const extent = Math.max(...maximum.map((value, axis) => value - minimum[axis]), 1);
  if (Math.abs(volume6) <= extent ** 3 * 1e-12) return THREE.DoubleSide;
  return volume6 > 0 ? THREE.FrontSide : THREE.BackSide;
}

export function setModelVisibility(
  modelGroup, metalDepthGroup, visible, currentSurfaceVisible = false,
) {
  // A surface-current layer already is the visible conductor skin.  Keep the
  // colorless metal pass for correct hidden-surface rejection, but do not draw
  // the ordinary model polygons underneath the scalar surface.
  modelGroup.visible = visible && !currentSurfaceVisible;
  metalDepthGroup.visible = visible;
}
