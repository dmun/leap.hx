# leap.hx

A small Helix implementation of Leap-style motions using the Steel event
system.

## Installation

```sh
git clone https://github.com/mattwparas/helix.git -b steel-event-system
```

```sh
cargo xtask steel
```

```sh
forge pkg install --git https://codeberg.org/dmun/leap.hx
```

## Quickstart

Import the plugin and bind the motions you want:

```scheme
(require "leap/boing.scm")

(keymap (global)
        (normal (s leap-forward)
                (S leap-backward)
                (A-s leap-bidirectional)
                (q boing-repeat)
                (Q boing-repeat-reverse)))
```

## Commands

- `leap-forward`, `leap-backward`, and `leap-bidirectional` narrow word starts
  with two characters. The nearest match is selected immediately; displayed
  labels select farther matches.
- `boing-repeat` and `boing-repeat-reverse` rediscover targets from the current
  cursor and repeat the last successful motion.

Lowercase queries follow Helix's `search.smart-case`; uppercase characters
match exactly.

## Development

Run all interaction tests with:

```sh
./tests/run.sh
```
