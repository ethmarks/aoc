# Advent of Code

My solutions to [Advent of Code](https://adventofcode.com/)!

## About

I started Advent of Code in 2026 because it sounded like a fun challenge. I've
started working through the backlog of past years' puzzles, but there's hundreds
of them, so it's taking quite a while.

All of my solutions are in [**Haskell**](https://www.haskell.org/) (unless I
decide to switch languages as some point), because it's a really interesting
language and you should use it. Each file is self-contained and only uses
[`base`](https://hackage.haskell.org/package/base), because importing files and
packages in Haskell is a minor hassle and I don't want to deal with it.

## Usage

This section is mostly so I don't forget how my tooling works.

Note that you'll need to provide your own input files. The expected format is
pretty self-explanatory: to add an input for `2015/1.hs`, save it as
`2015/1.txt`.

Prereqs:

- [Haskell/GHC](https://www.haskell.org/ghcup/install/#how-to-install) (I'm
  using GHC 9.10.3)
- [Just](https://github.com/casey/just#installation) for convenient command
  running (any version is probably fine, idk)
- [hyperfine](https://gihub.com/sharkdp/hyperfine#installation) for benchmarking
  (must be v2.0.0 or higher)

Also note that I've only tested this on Linux.

Every recipe has a single-letter alias because I've aliased `j` to `just` on my
machine, and I like being able to type `j d` in three keystrokes and instantly
run the program I'm working on.

All the recipes (except for `purge`) take `day` and `year` parameters, in that
order, and default to using the current day of the month and year. So
`just run 1 2015` will run day 1 of 2015.

- `run`: runs using `runghc` interpreter. Fast startup with no compilation time
  delay, but also no compiler optimizations, so it's be slower. Aliased to `d`
  (for 'day') and `r`.
- `compile`: compiles into a binary using GHC at O2 optimization level (the
  highest level). Saves the output to the same filename as the input but without
  the `.hs`, so `2015/1.hs` becomes `2015/1`. It usually only takes a few
  hundred milliseconds to compile. Aliased to `c`.
- `execute`: runs the binary produced by `compile` and pipes in the input text
  file (because all programs read the input from stdin). Aliased to `e`.
- `bench`: benchmarks the binary produced by `compile` using hyperfine. Aliased
  to `b`.
- `purge`: removes all `.o`, `.hi` (intermediate files produced by GHC) and
  binary files from every directory. Just so that they don't clutter up my
  navigator pane). Aliased to `p`.

For example, to compile and benchmark day 8 of 2026, you might run:

```sh
just c 8 2026 && just b 8 2026
```
