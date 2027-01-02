# Setun — a Setun-70 emulator in Scala 3

A pure emulator of the Setun-70 balanced ternary computer: core model
(trits, trytes, words, arithmetic), a Scala DSL for ternary programs, and
the two-stack machine itself. The name "tritium" is reserved for Caleb's
future original ternary engine (this project serves it, hence the
`io.tritium` org); don't reintroduce "tritium" into package or module
names here.

## Build & test

- `sbt compile` — build everything
- `sbt test` — run all tests (munit), on the JVM, as JavaScript and as WebAssembly
  (needs Node 22 or newer)
- `sbt "core/testOnly setun.core.*"` — core tests only
- `sbt web/site` — build the web page into `target/site` (open its
  `index.html` directly; no server needed)
- `core`/`machine` are the JVM projects, `coreJS`/`machineJS` the Scala.js
  ones, built from the same sources: keep main code free of JVM-only APIs.
- `webWasm` links the page to WebAssembly and runs every module's tests that
  way. `@JSExport` does nothing there, so don't rely on it. `index.html`
  chooses between the two builds and falls back to JavaScript (`main.js`).

## Layout

- `modules/core` — trit/tryte/word arithmetic and the DSL
  (`setun.core.dsl`: `t"+0-"`/`w"..."` literals, `Int.bt`, `Long.bw`).
  Trits are `-`/`0`/`+`; a tryte is 6 trits, a word 18, MSB first.
- `modules/machine` — the Setun-70 emulator: `Memory` (27 pages × 81
  trytes, pages −13…+13, RAM from +5), `Instruction.decode`, and
  `Machine.step`, a pure `MachineState => MachineState`. The spec is
  `docs/setun-70/instruction-set.md`; deviations must be commented.
  The full instruction set is implemented; devices are pure state
  (drums as page maps, I/O channels as input queues/output logs a
  driver fills and drains between steps). The operand stack is
  memory-backed behind `ph:pa` (page = ph + 9, word slots −13…+13);
  `MachineState.operands` is a derived view, `withStack` seeds it.
- `setun.machine.History` — a run that steps both ways without limit:
  checkpoints every 256 entries, the states between recomputed. Changes
  from outside the machine (channel input) go through `edited`, or going
  back would lose them.
- `setun.machine.Branches` — a tree of runs: each branch is a `History` that
  shares its past states with its parent. `Branches.edit` applies an `Edit`
  (the changes that can be made by hand) and starts the branch. Only channel
  input at the end of a run stays in that run.
- `setun.machine.TapeRow` / `Symbols` — what the I/O channels carry: a row of
  seven holes per symbol, and the machine's symbol set. `step` faults on an
  empty channel; `Machine.waitingFor` lets a driver wait instead.
- `setun.machine.asm` — the assembler DSL: `Asm.page(n) { push(const(5));
  op(BasicOp.SAddT); jump("label") }` → a bootable `Program`. Two-pass
  (labels fix up at finish), constant pool grows from the page tail.
  Write machine tests with it; don't hand-assemble trytes.
- `setun.machine.asm.TextAssembler` — the same from plain text, through
  `LineParser` (one line → `Statement`) and then `AsmBuilder`. The syntax is
  described in `docs/assembly.md`; keep the two in step.
- `modules/web` — the browser page (Laminar, Scala.js only); HTML and CSS
  are in `modules/web/static`. No bundler: `web/site` copies the linker
  output next to them. Design for desktop first; a mobile version comes later.
  `Workspace` (pure: the texts being edited + a `Session`) is all of the
  page's state, and `Session` (pure: assembled program + `Branches`) all run
  state; the panels only render them. That includes playing: `Session.tick`
  moves a run that plays, and `Timeline` only supplies the clock. Moves made
  by hand go through `Session.moved`, which pauses. `Role` is what memory is for (program,
  data or stack): each role has one color, set at the top of `style.css` and
  used wherever the role shows up. `Drafts` keeps the texts in local
  storage. `ShareLink` is the format of links with a program in them: links
  already out there must keep working, so only add to it. `Address` keeps the
  address bar in step with the text.
  `Settings` (colors, closed sections) is how the page looks, kept apart from `Workspace`. A new section goes in a `Fold` with its own `Panel`.
  Colors are `light-dark()` pairs, so check both. `Reference`, the instruction
  card, takes its words from `Show.meaning`. Samples are assembly text in `Sample.scala`; the machine has no halt
  instruction, so `TextProgram.end` says where a program is finished.
  CI deploys `target/site` to Vercel (`.github/workflows/ci.yml`).
  `Playground` (pure) is a number taken apart; `NumberCard` shows it next to a
  clicked value (`Parts.value` makes one clickable), and `Converter` on a scale.
- `modules/web-converter` — no sources: links `setun.web.Converter` by itself,
  for `converter.html`, which blog posts show in a frame (`docs/converter.md`).
- `docs/setun-70/` — reference material on the Setun-70 architecture.
  Consult these before making architectural decisions about the emulator.

## Conventions

- Scala 3 syntax (significant indentation, `enum`, extension methods).
- Balanced ternary display convention: `-`, `0`, `+`, MSB first.
- Tests: munit; prefer exhaustive/property-style checks over examples —
  tryte range is small enough to test exhaustively.
- Commit messages don't need haiku in this repo (Caleb may still write some).
- Bugs, features and docs live on GitHub (issues, PRs, wiki); the project's
  Notion page is for private notes, so don't copy them into the repo.
