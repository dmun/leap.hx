send 's'
send 'a'
send 'b'
send 's'
wait_for '1:17'

send 's'
send 'z'
wait_for 'boing: no match'

send 'q'
wait_for '1:25'
