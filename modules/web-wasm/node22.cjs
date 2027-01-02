// Lets Node 22 run the WebAssembly tests. Scala.js takes its string constants
// from imports whose name is the text itself, which newer engines fill in by
// themselves ("importedStringConstants"). Here an object does it, by answering
// every name with that name. Loaded before the tests; see webWasm in build.sbt.
if (parseInt(process.versions.node) < 25) {
  const instantiate = WebAssembly.instantiate
  WebAssembly.instantiate = (bytes, imports, options) =>
    instantiate(bytes, { ...imports, [options.importedStringConstants]: new Proxy({}, { get: (_, text) => text }) }, options)
}
