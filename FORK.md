# Ru and ry

Ru is a fork of [ry](https://github.com/felix-andreas/ry) by Felix Andreas and contributors. ry's
runtime, compiler, type checker, tools and tests are their work, and this repository keeps ry's
full history. Ru started from commit `78938dfd` (ry 0.5.1 and later changes, 25 December 2026).

## The aim

Ru does exactly what GNU R does, only much faster, and shows it in a way the R community can check
for itself. When speed and GNU R's behaviour conflict, GNU R's behaviour wins.

## What Ru adds

- `crates/compare`: runs any R files on GNU R and Ru, one expression at a time, and reports every
  difference. `programs/` generates random programs for it; `cases/` holds R's traps, such as lazy
  arguments.

- Faster vectors, tables and matrices: `rbind`, `merge`, `match`, `split`, sums and matrix products
  work in blocks and on every core, and give GNU R's last digits.
- Runs on Apple silicon checked against GNU R on the same Mac.

`tools/bench/rerun.sh` times GNU R, ry and Ru side by side on your own machine.

The engine that Ru had before the fork is on the branch `from-zero`.

## Licence

ry's licence terms apply unchanged; see `LICENSE`. Files that Ru adds are under the GNU GPL, version
2 or later, unless they say otherwise. The built program can only be passed on under version 3 or
later of the GPL, because it links crates under Apache-2.0.

## Taking over changes from ry

    git remote add upstream https://github.com/felix-andreas/ry
    git fetch upstream
    git merge upstream/main

Crates, files and the `ry` command keep their names, so that merging stays easy. Fixes that are not
specific to Ru are worth offering to ry.
