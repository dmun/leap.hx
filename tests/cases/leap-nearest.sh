send 's'
send 'a'
wait_for 'sb4cdef'

send 'b'
wait_for '1:9'

send $'\033'
settle
refute 'sb4cdef'
