function dominantAxis(normal) {
  let axis = 0;
  for (let candidate = 1; candidate < 3; ++candidate)
    if (Math.abs(normal[candidate]) > Math.abs(normal[axis])) axis = candidate;
  return axis;
}

function fallbackSample(point, normal, side, fallbackOffset) {
  return {
    point: point.map((value, axis) =>
      value + side * fallbackOffset * normal[axis]),
    offset: fallbackOffset,
    adaptive: false,
  };
}

// Surface-form OpenEMS conductors are constrained to Yee-aligned facets.
// Sample at the center of the first retained Yee interval on the requested
// side.  This keeps each sample in the cell adjacent to the conductor instead
// of applying one body-wide metric offset that can cross a narrow gap.
export function adjacentYeeSample(
  coordinates, point, normal, side, fallbackOffset, tolerance = 1e-12,
) {
  const axis = dominantAxis(normal);
  const normalComponent = normal[axis];
  if (Math.abs(normalComponent) < 1 - 1e-6)
    return fallbackSample(point, normal, side, fallbackOffset);

  const direction = Math.sign(normalComponent) * Math.sign(side || 1);
  const surface = point[axis];
  const values = coordinates[axis];
  let neighbor;
  if (direction > 0) {
    for (const value of values)
      if (value > surface + tolerance) {
        neighbor = value;
        break;
      }
  } else {
    for (let index = values.length - 1; index >= 0; --index)
      if (values[index] < surface - tolerance) {
        neighbor = values[index];
        break;
      }
  }
  if (neighbor === undefined)
    return fallbackSample(point, normal, side, fallbackOffset);

  const sample = [...point];
  sample[axis] = (surface + neighbor) / 2;
  return {
    point: sample,
    offset: Math.abs(sample[axis] - surface),
    adaptive: true,
  };
}
