---
layout: page
title: Scheduling
parent: Runtime System
---

# Scheduling

MPL's scheduler, **spork**, combines work stealing with heartbeat-based
parallelism management. A fork in the program does not create a parallel task
right away. Instead, each processor receives **tokens** at regular intervals
(heartbeats), and a pending fork becomes a real, stealable task only when the
processor has a token to spend on it. This is meant to keep fine-grained
parallelism cheap without manual granularity control.

Main source location: [`basis-library/schedulers/spork/`](https://github.com/MPLLang/mpl/tree/main/basis-library/schedulers/spork/)

## Sporks

All of the parallel primitives in `ForkJoin` (`par`, `parfor`, `parform`,
`reducem`, `pareduce` and `pareduceBreakExn`) are built on one primitive,
`spork`:

```sml
val spork: {tokenPolicy: TokenPolicy, body: unit -> 'a, spwn: unit -> 'b,
            seq: 'a -> 'c, sync: 'a * 'b -> 'c,
            unstolen: ('a -> 'c) option} -> 'c
```

A spork runs `body` and marks `spwn` as work that may run in parallel.

* If `spwn` is never promoted to a task, the result of `body` goes to `seq`,
  which carries on sequentially.
* If `spwn` is promoted and another processor steals it, the two results are
  combined with `sync`.
* If `spwn` is promoted but nobody steals it, the result of `body` goes to
  `unstolen`, or to `seq` when `unstolen` is `NONE`.

For `par (f, g)`, `body` is `f`, `spwn` is `g`, `seq` runs `g` after `f`, and
`sync` pairs the two results.

## Heartbeats and tokens

Each heartbeat refills the tokens of the processor that receives it (up to
`heartbeat-tokens`), and the processor then promotes pending sporks until it
runs out of tokens or has no pending spork left to promote.
Promoting a spork costs one token. When a spork is entered and the processor
already has a token, it promotes right away (an **eager spawn**) instead of
waiting for the next heartbeat.

When a spork is promoted, its **token policy** decides how the processor's
remaining tokens are split with the new task:

* `TokenPolicyFair`: the new task gets half of them.
* `TokenPolicyKeep`: the new task gets none.
* `TokenPolicyGive`: the new task gets all of them.

Heartbeats are delivered as signals. With few processors, an interval timer
raises `SIGALRM`, and the processor that handles it relays the heartbeat to all
the others with `SIGUSR1`. When there are more processors than the relayer
threshold, the last processor runs no user code: it runs a loop
(`relayerLoop` in `runtime/gc/handler.c`) that broadcasts the heartbeats
instead of the timer, so the program runs on the other processors.

## Work stealing

Each processor keeps its promoted tasks in a deque (`DequeABP.sml`). A
processor that runs out of work picks other processors at random and tries to
steal from their deques. After many failed attempts in a row, it calls
`MLton.GC.collect` and sleeps briefly before trying again.

## Run-time options

These options go between `@mpl` and `--` on the command line of an MPL
executable (see `runtime/gc/init.c`):

* `heartbeat-us <N>`: the interval between heartbeats, in microseconds.
  Default 500.
* `heartbeat-tokens <N>`: the number of tokens a processor has after each
  heartbeat, and the most it can hold. Must be non-negative. Default 30.
* `heartbeat-relayer-threshold <N>`: use a dedicated relayer processor when
  there are more than `N` processors. Must be at least 1. Default 16.
* `heartbeat-stats`: at exit, print timing statistics about heartbeat signals
  and handlers for each processor.

{: .todo}
Describe how promotion picks the next promotable frame, how joins work, and
how the scheduler interacts with the heap hierarchy and entanglement
management.
