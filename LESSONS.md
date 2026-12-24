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
