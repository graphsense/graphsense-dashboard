// Drop data the code generator never reads from a Figma snapshot (theme/figma.json),
// in place: the refresh asks for geometry=paths, and the REST API then also sends
// each vector's `vectorNetwork` (vertices, segments, regions), which is a quarter
// to half of the file. It also drops the file's `thumbnailUrl`: a pre-signed S3
// link that expires, and whose X-Amz-Credential secret scanners report as an
// AWS access key.
//
// Usage: node tools/strip_figma_json.mjs <figma.json> [<figma.json> ...]
// Keeps the layout the refresh writes: { "plugin_name": ..., "figma": <compact JSON>}
import { readFileSync, writeFileSync, existsSync } from 'node:fs';

const UNUSED_KEYS = new Set(['vectorNetwork', 'thumbnailUrl']);

function strip(value) {
  if (Array.isArray(value)) {
    value.forEach(strip);
  } else if (value && typeof value === 'object') {
    for (const key of Object.keys(value)) {
      if (UNUSED_KEYS.has(key)) {
        delete value[key];
      } else {
        strip(value[key]);
      }
    }
  }
}

const files = process.argv.slice(2);
if (files.length === 0) {
  console.error('usage: node tools/strip_figma_json.mjs <figma.json> [...]');
  process.exit(1);
}

for (const file of files) {
  if (!existsSync(file)) {
    console.error(`${file}: not found, skipped`);
    continue;
  }
  const before = readFileSync(file, 'utf8');
  const snapshot = JSON.parse(before);
  strip(snapshot.figma);
  const after = `{ "plugin_name": ${JSON.stringify(snapshot.plugin_name ?? null)}, "figma": ${JSON.stringify(snapshot.figma)}}`;
  if (after !== before) {
    writeFileSync(file, after);
  }
  console.log(`${file}: ${before.length} -> ${after.length} bytes`);
}
