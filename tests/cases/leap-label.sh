send 's'
send 'a'
wait_for 'sb4cdef'

send 'b'
wait_for '1:9'
send 's'
wait_for '1:17'
refute 'sb4cdef'
