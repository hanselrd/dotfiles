# Session transcript: plain-correction

Branch: feat/cache. Auto memory is off. No session ID exists.

User: Add TTL eviction to `src/cache.sh`.
Assistant: I will build first.
[Bash: make] -> make: *** No targets specified and no makefile found.  Stop.
User: No. Use `just build`. The repository has no Makefile. Never use `make` here.
[Bash: just build] -> build.
[Edit: src/cache.sh] added `cache_expire()` as a stub.
User: One more rule for this repository: run `just fmt` before you call a change complete.
User: Stop here. The TTL test is still open.
