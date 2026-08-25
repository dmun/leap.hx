(require "helix/misc.scm")
(require "helix/keymaps.scm")
(require "helix/commands.scm")
(require "helix/configuration.scm")

(require "../boing.scm")

(set-status! "Loaded helix/init.scm")

; (line-number "absolute")
(set-option! 'gutters '())

(keymap (global)
        (normal (s leap-forward)
                (S leap-backward)
                (A-s leap-bidirectional)
                (z sneak-forward)
                (Z sneak-backward)
                (t clever-f-forward)
                (T clever-f-backward)
                (d flash)
                (q boing-repeat)
                (Q boing-repeat-reverse)))
