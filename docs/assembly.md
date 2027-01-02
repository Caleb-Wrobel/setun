# Writing Setun-70 programs as text

`setun.machine.asm.TextAssembler` turns text like this into a program that is
ready to run:

```
; Adds 5 + 4 + 3 + 2 + 1
  push [counter]
loop:                     ; the counter is on top of the stack here
  push [total]
  S+T                     ; total + counter
  push ref [total]
  W=S                     ; store it
  YFT                     ; drop it from the stack
  push [counter]
  push 1
  S-T
  push ref [counter]
  W=S
  jump loop if positive   ; leaves the counter on the stack
  YFT
  push [total]

org 0
counter: data 5
total:   data 0
```

There is one instruction per line. Everything after `;` is a comment.
Indentation and blank lines don't matter. Instructions and keywords can be in
capitals or not, but labels have to match exactly.

## Instructions

The 54 basic and special operations are written as their mnemonics from the
[instruction set](setun-70/instruction-set.md): `S+T`, `L*T`, `W=S`, `LG2` and
so on. They work on the operand stack and take nothing after them. T is the
word on top of the stack, S the one below it, and t the first (most
significant) tryte of T.

| Written as | What it does |
|---|---|
| `push 5` | Push a number. |
| `push t=16` | Push a word with 16 in t and zeros below. Shifts, jumps and a few others take their number from t. |
| `push [total]` | Push the tryte in memory at the label `total`. |
| `push [total:3]` | Push the 3 trytes that start there. |
| `push ref [total]` | Push a reference to that cell, for `W=S` (store S there) and `T=W` (load from there). Also takes a length. |
| `jump loop` | Jump to the label `loop`. |
| `jump loop if positive` | Jump if the word on top of the stack is positive. Also `if zero` and `if negative`. The word stays on the stack. |
| `macro 0` | Make system call 0. The number goes from −13 to +13. |

Numbers that are pushed are kept at the end of the page, where the assembler
puts them by itself. The same number is only stored once. A jump takes up two
instructions: it pushes the address, and then does `C=T`, `CLT`, `CET` or
`CGT`.

## Numbers

Numbers are decimal (`5`, `-12`) or balanced ternary after `0t` (`0t+0-` is 8).
A tryte holds −364 to 364, and a word −193710244 to 193710244.

## Labels

`loop:` names the address of whatever comes next, on the same line or below. A
label starts with a letter and can contain letters, digits and `_`. It can be
used before it is defined, but only on its own page.

A label can stand wherever a number can be pushed, stored or used as an
address. `push [total]` pushes what is stored at `total`, while `push total`
pushes the address itself.

## Data

| Written as | What it does |
|---|---|
| `data 5, -1, 0t+0-` | Put trytes here, one per value. `data ref [total]` stores a reference. |
| `word 100000` | Put words here, 3 trytes each. |
| `org 0` | Continue at address 0 of the page. Addresses go from −40 to 40. |

## Pages

| Written as | What it does |
|---|---|
| `page 6` | What follows goes on page 6, from address −40. |
| `mode user` | Start in user mode. |

Without a `page` line, the program goes on page 5, the first page of RAM. Pages
−13 to 4 are read-only for the program, and the operand stack is on page 9
unless the program moves it.

`[total]` looks on the page in register h[0]. `h-[5]` and `h+[5]` go through
h[−1] and h[+1], to reach other pages. All three start out at the program's
first page; `LH1`, `LH2` and `LH3` change them. Pushed numbers and jumps go
through h[0] too, so code on another page can't use them until h[0] points
there. A cell of 2 trytes can only be reached with `h-[5:2]` or `h+[5:2]`,
because the machine has no such instruction for h[0].

The machine starts in system mode, which allows everything except system calls.
User mode allows system calls but not the special operations. A system call
pushes its parameter, from address −27 + its number on page −13, and continues
at address −13 of that page:

```
mode user

page 5
  macro 0

page -13
org -27
  data 7      ; the parameter of macro 0
org -13       ; every system call starts here
  LG2         ; write the parameter to channel 2
  RMC         ; return to the user program
```

## Input and output

`CG1`, `CG2` and `CG3` read one symbol from a channel and push it, and `LG1`,
`LG2` and `LG3` write T to a channel and drop it. A symbol is a tryte, and it is
in t both ways. The codes are in the
[symbol set](setun-70/Setun_70_Symbol_Set.pdf): `0` is 364 and a full stop is
−361, for example. Letters that look the same in Russian and English have one
code, and there are no small letters.

On the web page, a program that reads an empty channel waits until you send
something. `Machine.step` faults there instead, and `Machine.waitingFor` tells
beforehand.

## Start and end

A program starts at the first instruction of the first page in the text. The
machine has no halt instruction, so a program counts as finished when it
reaches the label `end` on that page. Without that label, the end is just after
the page's last instruction.

## Using it from Scala

```scala
import setun.machine.asm.*

TextAssembler.assemble(source) match
  case Right(program) => Machine.run(program.boot, 7)
  case Left(errors)   => errors.foreach(e => println(s"line ${e.line}: ${e.message}"))
```

Mistakes come back together, in three rounds: lines that can't be read, then
problems with labels and pages, then pages that are too full.
`program.lineAt(page, address)` gives the line an instruction came from.
