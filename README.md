# <img align="left" width="150" height="120" src="../media/rabbit-transparent.png?raw=true"> leap.hx

Helix implementation of [leap.nvim](https://codeberg.org/andyg/leap.nvim).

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
Import the plugin:

```scheme
(require "leap/leap.scm")
```

Set keymaps:

```scheme
(keymap (global)
        (normal (s leap-forward)
                (S leap-backward)))
```

or:

```scheme
(keymap (global)
        (normal (s leap-bidirectional)))
```

## Features not implemented
- cross window jumping
- repeatable jumps
- none of the experimental modules
- no multicursor implementation, not worth the complexity and doesn't really make sense
- 

## 
