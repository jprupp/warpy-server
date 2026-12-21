# Instructions for Claude

## Tests rest on events, not on time

A test passes or fails only on an event: a message seen, a thread's state, a
variable the code fills, a count. No sleep-then-look, no "nothing happens
within N ms", no elapsed-time bound, no timeout whose expiry is the pass. A
timeout is a generous backstop whose expiry is a failure; polling in place of
an event backs off from tens of milliseconds to a few hundred. (JP, 21 Dec 2026)
