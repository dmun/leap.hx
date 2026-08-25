send 's'
send 'a'
wait_for 'sb4cdef'

send $'\033'
settle
refute 'sb4cdef'
wait_for '1:1'
