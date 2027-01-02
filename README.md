# Setun

[![CI](https://github.com/Caleb-Wrobel/setun/actions/workflows/ci.yml/badge.svg)](https://github.com/Caleb-Wrobel/setun/actions/workflows/ci.yml)
[![codecov](https://codecov.io/gh/Caleb-Wrobel/setun/graph/badge.svg)](https://codecov.io/gh/Caleb-Wrobel/setun)
[![Scala 3](https://img.shields.io/badge/scala-3.7.1-DC322F.svg)](https://www.scala-lang.org/)

An emulator for the Soviet [Setun-70](https://en.wikipedia.org/wiki/Setun)
balanced ternary computer, in Scala 3. Built as the reference substrate
for a future original ternary engine, *tritium* — hence the `io.tritium`
organization.

## Status

- ✅ `setun-core`: trit and tryte (6-trit, ±364) arithmetic with a DSL
  (`t"+0-"` string-interpolated literals, `42.bt`)
- ✅ 18-trit `Word`: ternary multiplication, shifts (`w"..."`, `Long.bw`)
- ✅ Instruction set spec: `docs/setun-70/instruction-set.md` (81 ops, encoding, modes)
- ✅ Machine model, phase 1 (`setun-machine`): paged memory, decode of
  all tryte forms, pure `step` interpreter running B1–B27 + register specials
- ✅ Ternary assembly DSL (`setun.machine.asm`): mnemonics, labels,
  deduplicated constant pool, assembles to bootable memory pages
- ✅ The same as plain text (`TextAssembler`), with errors by line; the
  syntax is in [`docs/assembly.md`](docs/assembly.md)
- ✅ Macro-operations (system calls): page −13 dispatch, cb/cc linkage,
  CMC/RMC/LMC, mode enforcement
- ✅ Drum paging (LQ/CF/LF) and I/O channels (CG/LU/LG): the full
  instruction set runs; devices are modeled purely (drums as page maps,
  channels as input queues and output logs a driver fills and drains)
- ✅ Memory-backed operand stack: the stack lives in a RAM page behind
  the `ph:pa` pointer as on the hardware, so EXP and LP switch between
  real stacks — the machine's coroutine/context-switch mechanism works

## Web page

Live at [setun.notthementalist.com](https://setun.notthementalist.com).

`modules/web` is a [Laminar](https://laminar.dev) page that runs the
emulator in the browser. Pick a sample program, change it or write your own
([syntax](docs/assembly.md)), and step it forward and back; the page shows the registers, the operand stack and memory, and marks
what each step changed. The ← and → keys step, R resets, E runs to the end.

Programs can read and write text on the three I/O channels, in the machine's own
[symbol set](docs/setun-70/Setun_70_Symbol_Set.pdf). One that finds no input
waits until you type some. Input is part of the run, so it is replayed with it.

Click a value on the stack, in R, Y or e, or in an open page of memory to take
it apart: a card shows what each trit adds, and lets you flip trits or type
another number. Nothing you do there changes the machine.

The run also plays by itself, forward (P) or backward (B), at 1 to 1000 steps
a second, and the timeline goes straight to any step that has already run.

**Copy link** makes a link that opens the page with your program in it, for a
blog post or a friend. The whole program is in the link itself, and it is never
sent to the server. Opening one leaves the reader's own programs as they were.

The instruction set opens as a card beside the program (I, and Esc to close it).
Sections close by their headings, and the colors can be light, night or the
device's own; the page remembers both.

At any step you can change a stack word, a register or a memory cell. The
change starts a branch with its own future; the run it came from stays as it
was, and you can switch between them.

```bash
sbt web/site    # builds the finished page into target/site
```

The page is built twice from the same sources: as WebAssembly, which runs the
emulator about 1.5 times as fast, and as JavaScript. `index.html` starts the
first where the browser supports it (Chrome 137, Firefox 134 or Safari 26) and
the second everywhere else.

Open `target/site/index.html` directly; it needs no server, though from disk it
always runs as JavaScript. `sbt ~web/site`
rebuilds on every change. To try it on another device on the same network, run
`python3 -m http.server -d target/site` and open port 8000 on your
computer's address.

CI publishes the same files to Vercel: `main` to production, and each pull
request to its own preview link.

A smaller page, [`converter.html`](https://setun.notthementalist.com/converter.html),
converts between decimal and balanced ternary on a balance scale.
[`docs/converter.md`](docs/converter.md) says how to put it in a blog post.

## Quick start

```bash
sbt test   # JVM, JavaScript and WebAssembly; the latter two need Node 22 or newer
```

```scala
import setun.core.*
import setun.core.dsl.*

val a = t"+0-"      // 8
val b = 34.bt       // +0-0+
a + b               // ++-0-0 (42)
```

Assemble and run a Setun-70 program:

```scala
import setun.machine.*, setun.machine.asm.Asm, Asm.*

val prog = Asm.page(5):
  push(const(5)); push(const(7))
  op(BasicOp.SAddT)                   // 12
  push(const(3)); op(BasicOp.LMulT)   // R := 12, S:Y := 3 × 12 × 3²
  push(constSenior(16)); op(BasicOp.LST)

Machine.run(prog.boot, 7).operands.head.toLong  // 36
```

The full instruction set runs — macro-operations (system calls), drum
paging, and I/O channels included. A macro handler on page −13 that
echoes its dispatch parameter to an output channel:

```scala
val sys = Asm.page(-13):
  data(-27, Seq(Tryte.fromInt(7))) // dispatch parameter for macro 0
  org(-13)                         // common handler entry m[−13,−13]
  op(SpecialOp.LG2)                // write the parameter to channel 2
  op(SpecialOp.RMC)                // return to user code

val user = Asm.page(5) { macroOp(0) }

val mem = Memory(Map(-13 -> sys.page, 5 -> user.page))
val m0  = MachineState.initial(mem).copy(c1 = Trit.N, cPage = 5) // user mode
Machine.run(m0, 3).channels(Trit.Z).output  // Vector(7·3¹² — the parameter, as a word)
```

Devices are pure state: drums are page maps, channels are input queues
and output logs — a driver (or test) fills and drains them between
steps, so any `MachineState` snapshot is replayable.

## Reference material

Setun-70 documents live in `docs/setun-70/`.
