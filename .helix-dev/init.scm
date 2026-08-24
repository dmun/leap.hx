(require "helix/misc.scm")
(require "helix/keymaps.scm")
(require "helix/commands.scm")
(require "helix/configuration.scm")

(require "../boing.scm")

(set-status! "Loaded helix/init.scm")

; (line-number "absolute")
(set-option! 'gutters '())

(keymap (global)
        (normal (s boing)))
