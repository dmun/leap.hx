send 's'
send 'a'
send 'b'
wait_for '1:9'

# w is not a Leap label. The component closes and lets normal mode process it.
send 'w'
wait_for '1:16'
refute 'sb4cdef'
