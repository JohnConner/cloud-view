# Lessons learned

## A spoken phrase needed a small word that wasn't there

- **What went wrong**: "zoom in records dot lisp" did nothing. Only "zoom in on records" was a command.
- **Why**: the phrases took "on" for granted, but people leave such words out, and the recognizer drops them.
  The tests had only the full forms. The reason, "(not a command)", stood in small type after the text, where a
  long text cut it off, so it looked as if nothing had happened.
- **Fix**: `*phrases*` in `src/phrases.lisp`, and a red notice that begins with the reason (`describe-voice` in
  `src/render.lisp`). Branch `zoom-without-on`.
- **Rule**: for each phrase with a name, test it without its small words too, and with the name missing. If
  something that was asked for isn't done, say so first, not at the end of a line.

## A table remembered a file that was gone

- **What went wrong**: a new project in `local-projects` was sometimes not found, only when one with the same
  name had been elsewhere before. The tests failed now and then.
- **Why**: `find-asd-file` took the file from the table `*other-asds*` without looking whether it still existed,
  so the old path hid the new one. It showed only sometimes, because Quicklisp's own index, which is asked
  first, misses what was added in the same second as it was written.
- **Fix**: `existing-file` in `src/system.lisp`. Branch `open-project`, test `names-of-systems-that-moved`.
- **Rule**: check that a remembered path still exists before it is preferred to another way of finding the file.
  When a test fails only now and then, find the cause before running it again.
