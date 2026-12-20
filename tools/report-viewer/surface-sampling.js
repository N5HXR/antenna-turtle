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

export function coordinateBracket(coordinates, value) {
  const last = coordinates.length - 1;
  const ascending = coordinates[0] <= coordinates[last];
  if (last === 0 || (ascending ? value <= coordinates[0] : value >= coordinates[0]))
    return [0, 0, 0];
  if (ascending ? value >= coordinates[last] : value <= coordinates[last])
    return [last, last, 0];
  let low = 0, high = last;
  while (high - low > 1) {
    const middle = Math.floor((low + high) / 2);
    if (ascending ? coordinates[middle] <= value : coordinates[middle] >= value)
      low = middle;
    else high = middle;
  }
  return [low, high,
    (value - coordinates[low]) / (coordinates[high] - coordinates[low])];
}

export function planarPhasorAt(loaded, component, point) {
  const choices = ["x", "y", "z"].map((axis, index) => {
    const [low, high, mix] = coordinateBracket(loaded.capture[axis], point[index]);
    return low === high ? [[low, 1]] : [[low, 1 - mix], [high, mix]];
  });
  let real = 0, imaginary = 0;
  for (const [x, xWeight] of choices[0])
    for (const [y, yWeight] of choices[1])
      for (const [z, zWeight] of choices[2]) {
        const weight = xWeight * yWeight * zWeight;
        if (weight === 0) continue;
        const sample = x + loaded.nx * (y + loaded.ny * z);
        const offset = sample + loaded.sampleCount * component;
        real += loaded.real[offset] * weight;
        imaginary += loaded.imaginary[offset] * weight;
      }
  return { real, imaginary };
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
