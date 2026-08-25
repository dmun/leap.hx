send 'g'
send 'e'
wait_for '3:1'
send 'g'
send 'l'
wait_for '3:47'

send 'S'
send 'a'
send 'b'
wait_for '3:41'
send $'\033'
settle
refute 'Vb3cdef'
