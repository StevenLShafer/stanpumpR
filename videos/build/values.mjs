// Reading values.R's answer.
//
// Its own module, and not a closure inside build.mjs, because build.mjs runs
// its main() on import and so cannot be reached from the tests.

// The answer is the last JSON OBJECT printed: values.R runs under
// pkgload::load_all(), which writes its own chatter to stdout, so the object
// has to be picked out of it rather than assumed to be the whole output.
//
// `[]` is the same answer in a different shape. An episode may declare no
// `values:` at all -- episode 2 is about the papers, and every number in it
// is a paper's -- and R's lapply over nothing returns an UNNAMED empty list,
// which jsonlite writes as an array. values.R now names it, so it prints
// `{}`; this reads the older shape too, because an empty set of values is a
// legal answer and the render should not die at its first stage over the
// punctuation it arrived in. That is exactly what happened to episode 2.
export function valuesFromOutput(out) {
  const lines = String(out ?? '').trim().split(/\r?\n/).map(l => l.trim());
  const object = lines.filter(l => l.startsWith('{')).pop();
  if (object) return JSON.parse(object);
  if (lines.filter(l => l === '[]').pop()) return {};
  return null;
}

// `<<...>>` is values.R reporting why one could not be resolved; an empty or
// non-scalar value is one that resolved to nothing, which would leave the
// sentence with a silent gap where its number belongs (CodeRabbit, PR #1250).
export function unresolvedValues(values) {
  return Object.entries(values || {}).filter(([, v]) =>
    v === null || v === undefined || typeof v === 'object' ||
    String(v).trim() === '' || String(v).startsWith('<<'));
}
