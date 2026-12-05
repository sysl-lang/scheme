# scheme

A Scheme interpreter written in [sysl](https://github.com/sysl-lang/sysl), aiming at R7RS-small:
proper tail calls, first-class re-entrant continuations, `dynamic-wind`, `syntax-rules` with hygiene,
the exact numeric tower, and a heap of its own with a tracing collector, so the cycles Scheme
programs make all the time are reclaimed.

## Try it

```
cd scheme && sysl build . && cd ..
scheme/scheme tests/conformance/queens.scm
scheme/scheme
```

`scheme prog.scm` runs a program (status 1 and a report on stderr for an error nothing handled);
`scheme -k prog.scm` runs each top-level form to its end and goes on after an error; `scheme` alone
is a REPL.

## How it is built

- **Values** are a small enum with nothing counted in it: immediates (fixnums, flonums, characters,
  symbols, booleans, primitives) are held directly, and anything with identity is a handle into the
  interpreter's heap — pairs in a pair space of two parallel buffers, everything else in an object
  space.
- **Cycles are reclaimed by a mark-sweep collector over that heap**, not by sysl's reference counts.
  A closure defined in a body is stored in the environment it captures; a `letrec` of procedures is
  a ring; `set-cdr!` closes a list on itself. None of these has an edge that is structurally the
  "back" one, so `weak` cannot break them. Marking uses an explicit stack; a swept object's sysl-side
  storage (a string's buffer, a continuation's copied stacks) is released through sysl's counts. The
  collector runs only at the top of the machine's loop, where every live value is a root, so
  primitives allocate without rooting anything.
- **The code is a tree of nodes**, compiled once per top-level form with every variable resolved to a
  frame depth and slot or a global cell. Internal definitions become slots of the body's frame
  (`letrec*`); `let` makes a frame with no closure.
- **The machine keeps its continuation in two sysl buffers** — frames and operand values — so a call
  in tail position grows nothing (a ten-million-iteration loop runs in constant space), and deep
  non-tail recursion lives on the heap, not the C stack.
- **`call/cc` is full and re-entrant**: it copies both stacks into a continuation object, and invoking
  one copies them back, running the `after` and `before` thunks of `dynamic-wind` between here and
  there. Generators, cooperative threads and backtracking all work.
- **Hygiene is by renaming**: every symbol a template introduces becomes an alias that remembers the
  macro's defining scope, so the macro's temporaries never capture the user's variables, and its free
  identifiers mean what they meant where the macro was written. Literals match by
  `free-identifier=?`. A top-level `define` of an alias defines the plain name.
- **Numbers**: a fixnum overflows into a bignum (and a result that fits comes back), exact division
  makes rationals, and flonums are `f64`. There are no complex numbers.

## Conformance

chibi-scheme's `tests/r7rs-tests.scm` (BSD, vendored with its licence under `tests/chibi/`) passes
**1160** tests; **21** fail and **32** more forms cannot run, all but one because of complex
numbers. The suite runs as one of the package's tests, which pins those counts.

```
cd scheme && sysl test .
```
