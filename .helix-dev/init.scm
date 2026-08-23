(require "helix/misc.scm")
(require "helix/keymaps.scm")
(require "helix/commands.scm")

(require "../boing.scm")

(set-status! "Loaded helix/init.scm")

(keymap (global)
        (normal (s boing)))
