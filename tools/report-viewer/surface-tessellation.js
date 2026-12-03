function interpolate(left, right, amount) {
  return left.map((value, axis) => value + amount * (right[axis] - value));
}

function clipAt(polygon, axis, boundary, keepGreater, tolerance) {
  if (!polygon.length) return [];
  const inside = point => keepGreater
    ? point[axis] >= boundary - tolerance
    : point[axis] <= boundary + tolerance;
  const result = [];
  let previous = polygon.at(-1);
  let previousInside = inside(previous);
  for (const current of polygon) {
    const currentInside = inside(current);
    if (currentInside !== previousInside) {
      const denominator = current[axis] - previous[axis];
      const amount = Math.abs(denominator) <= tolerance
        ? 0 : (boundary - previous[axis]) / denominator;
      result.push(interpolate(previous, current, Math.max(0, Math.min(1, amount))));
    }
    if (currentInside) result.push(current);
    previous = current;
    previousInside = currentInside;
  }
  return result;
}

function uniqueBreaks(values, minimum, maximum, tolerance) {
  const candidates = [minimum, maximum, ...values.filter(value =>
    value > minimum + tolerance && value < maximum - tolerance)].sort((a, b) => a - b);
  const result = [];
  for (const value of candidates)
    if (!result.length || value - result.at(-1) > tolerance) result.push(value);
  return result;
}

function triangleAreaSquared(points) {
  const [a, b, c] = points;
  const ab = b.map((value, axis) => value - a[axis]);
  const ac = c.map((value, axis) => value - a[axis]);
  const cross = [
    ab[1] * ac[2] - ab[2] * ac[1],
    ab[2] * ac[0] - ab[0] * ac[2],
    ab[0] * ac[1] - ab[1] * ac[0],
  ];
  return cross.reduce((sum, value) => sum + value * value, 0) / 4;
}

export function tessellateAxisAlignedTriangle(triangle, coordinates, tolerance = 1e-12) {
  const spans = [0, 1, 2].map(axis => {
    const values = triangle.map(point => point[axis]);
    return Math.max(...values) - Math.min(...values);
  });
  const normalAxis = spans.findIndex(span => span <= tolerance);
  if (normalAxis < 0) return null;
  const tangentAxes = [0, 1, 2].filter(axis => axis !== normalAxis);
  const [axisA, axisB] = tangentAxes;
  const bounds = tangentAxes.map(axis => {
    const values = triangle.map(point => point[axis]);
    return [Math.min(...values), Math.max(...values)];
  });
  const breaksA = uniqueBreaks(coordinates[axisA], ...bounds[0], tolerance);
  const breaksB = uniqueBreaks(coordinates[axisB], ...bounds[1], tolerance);
  const triangles = [];
  for (let a = 0; a + 1 < breaksA.length; ++a) {
    for (let b = 0; b + 1 < breaksB.length; ++b) {
      let polygon = triangle.map(point => [...point]);
      polygon = clipAt(polygon, axisA, breaksA[a], true, tolerance);
      polygon = clipAt(polygon, axisA, breaksA[a + 1], false, tolerance);
      polygon = clipAt(polygon, axisB, breaksB[b], true, tolerance);
      polygon = clipAt(polygon, axisB, breaksB[b + 1], false, tolerance);
      if (polygon.length < 3) continue;
      const samplePoint = [...polygon[0]];
      samplePoint[axisA] = (breaksA[a] + breaksA[a + 1]) / 2;
      samplePoint[axisB] = (breaksB[b] + breaksB[b + 1]) / 2;
      for (let vertex = 1; vertex + 1 < polygon.length; ++vertex) {
        const points = [polygon[0], polygon[vertex], polygon[vertex + 1]];
        if (triangleAreaSquared(points) > tolerance ** 4)
          triangles.push({ points, samplePoint });
      }
    }
  }
  return { normalAxis, tangentAxes, triangles };
}
