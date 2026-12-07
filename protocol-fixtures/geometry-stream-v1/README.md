# Geometry stream version 1 fixtures

These newline-delimited JSON files are implementation-neutral inputs for an
external Antenna Turtle viewer. Each line is one complete protocol envelope.

- `full-scene.ndjson` is the minimum complete reconstruction sequence.
- `incremental-rebuild.ndjson` adds a wire, clears the wire scope, and starts a
  new scene generation.
- `incomplete-provider.ndjson` demonstrates the required diagnostic and
  `snapshot.end.complete = false` behavior.
- `manifest.json` lists the expected message types and completion state.

Consumers should accept these files without importing Racket modules. Object
ids are opaque, triangle indices are zero-based, and all geometry dimensions
are metres.
