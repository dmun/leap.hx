send 's'
send 'a'
wait_for 'start ab1 ac1 sb2 sc2'

send 'c'
wait_for '1:11'
send 's'
wait_for '1:19'
refute 'sb2'
