export function resolveCurrentReference(mode, fixed, automatic, mixedUnits = false) {
  const fallback = Math.max(Number(automatic) || 0, Number.EPSILON);
  if (mode !== "fixed" || mixedUnits) return fallback;
  const requested = Number(fixed);
  return Number.isFinite(requested) && requested > 0 ? requested : fallback;
}

export function scaleCurrentMagnitude(value, reference, scale = "log", floorDb = -40) {
  const normalized = Number(value) / Math.max(Number(reference), Number.EPSILON);
  if (scale === "linear") return Math.max(0, Math.min(1, normalized));
  const decibels = 20 * Math.log10(Math.max(normalized, Number.EPSILON));
  return Math.max(0, Math.min(1, (decibels - floorDb) / -floorDb));
}

export function scaleSignedCurrent(value, reference, scale = "log", floorDb = -40) {
  const normalized = Number(value) / Math.max(Number(reference), Number.EPSILON);
  if (scale === "linear") return Math.max(-1, Math.min(1, normalized));
  const sign = Math.sign(normalized);
  const decibels = 20 * Math.log10(Math.max(Math.abs(normalized), Number.EPSILON));
  return sign * Math.max(0, Math.min(1, (decibels - floorDb) / -floorDb));
}
