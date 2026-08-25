send 'd'
send 'a'
wait_for 'sb3cdef'

send 'b'
send '4'
wait_for 'sb4cdef'

send 's'
wait_for '1:17'
refute 'sb3cdef'
