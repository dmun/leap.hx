(require "helix/misc.scm")
(require "helix/keymaps.scm")
(require "helix/commands.scm")
(require "helix/configuration.scm")

(require "../leap.scm")

(set-status! "Loaded helix/init.scm")

; (line-number "absolute")
(set-option! 'gutters '())

(keymap (global)
        (normal (s leap-forward)
                (S leap-backward)
                (A-s leap-bidirectional)
                (ret leap-repeat)
                (backspace leap-repeat-reverse)))
