# scheme

A Scheme interpreter written in [sysl](https://github.com/sysl-lang/sysl), aiming at the core of
R7RS-small: proper tail calls, first-class re-entrant continuations, `syntax-rules`, and a heap of
its own with a tracing collector, so the cycles Scheme programs make all the time are reclaimed.
