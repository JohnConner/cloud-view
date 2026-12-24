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

## Typing part of one choice took another

- **What went wrong**: at the question before a project closes, typing "close" chose "save the timings, then
  close". The test for it passed once, and failed later when two files got the same name in one second.
- **Why**: `choose` takes the first label that has the typed text anywhere, and that word was in two labels. The
  test only looked at the project that opened, not at whether anything had been saved.
- **Fix**: another label in `src/closing.lisp`. Branch `select-from-any-level`, test
  `asking-before-something-is-lost`.
- **Rule**: give each choice a word that no other label has, and test also that nothing else was done.

## The next frame undid where the camera was sent

- **What went wrong**: at the package or file level, `select` and `zoom-on` for a function neither brought it to
  the middle nor enlarged it.
- **Why**: selecting something deeper changes the level, but only when the next frame called `refresh-busy`.
  That then fitted the whole window, and dropped the focus that had just been set.
- **Fix**: `select` in `src/app.lisp` calls `refresh-busy` before it sets the focus. Branch
  `select-from-any-level`, test `selecting-by-name-from-any-level`.
- **Rule**: after a change that decides what is on screen, refresh that first and move the camera last. Test
  camera commands at each level of detail, with frames drawn after them.

## A shared library kept an unrelated project open

- **What went wrong**: after going from a project into alexandria, opening another project that uses alexandria too
  left the first one open, though the two have nothing to do with each other.
- **Why**: the new project was compared with everything on the trail, and libraries on it are related to almost
  everything. Trying it with real projects showed that, but it was reported as the rule instead of questioned.
- **Fix**: `chosen-projects` in `src/closing.lisp`. Branch `close-past-shared-library`, test
  `a-shared-library-keeps-nothing-open`.
- **Rule**: when dependencies decide whether projects belong together, try it with a library that both use. If what
  a rule does goes against what James asked for, change the rule or ask.

## The tests ran on another copy

- **What went wrong**: in a worktree all tests passed, but there were no more checks than before the new ones. They
  were those of `master`.
- **Why**: `local-projects` had just got a link `cloud-view` to the main copy. `asdf:test-system` looks for the
  system again after `asdf:load-asd`, and the link won.
- **Fix**: `(push (truename "./") asdf:*central-registry*)` in place of `asdf:load-asd`. That place is searched first.
- **Rule**: after adding tests, see that the number of checks has grown, and that the log compiles files of the copy
  that is meant.

## A noise took the reason away

- **What went wrong**: after "There is nothing called ..." any noise that the recognizer wrote nothing for cleared
  the red text, and the line at the bottom showed "Heard: ..." for the phrase before it once more.
- **Why**: `take-text` cleared why the last phrase did nothing before it looked whether there was a new one.
- **Fix**: `take-text` in `src/voice.lisp` ignores empty text. Branch `thanks-closes`, test
  `a-noise-takes-no-notice-away`.
- **Rule**: what comes from the microphone is often nothing. Look at that first, before changing any state.

## A minus sign was taken for a hyphen

- **What went wrong**: "pan left -20" went 20 percent to the left, as if there were no minus. "Rotate -90 degrees"
  would have turned the wrong way. It was found while adding numbers below zero, before anyone reported it.
- **Why**: `spoken-number` makes a space of each hyphen, for "twenty-five", and lost the sign with it.
- **Fix**: `spoken-amount` and `plain-minus` read the sign first. Branch `voice-rotate-pan-magnify`, test
  `phrases-that-are-spoken`.
- **Rule**: when punctuation is dropped from what was heard, look first at what else it can mean. If it stays
  unclear, as in "rotate-90", refuse it instead of guessing.

## The manual listed phrases that did nothing

- **What went wrong**: the table of spoken commands had "classes", "conditions" and others as they are, but
  only "show classes" was understood. Three captions in the README had numbers from older pictures, and one
  picture had a trail that the viewer no longer makes.
- **Why**: the tips were tested, but the manual was not. The pictures were retaken without reading what stands
  below them. That is a guess from the history.
- **Fix**: test `phrases-in-the-manual`, which tries each phrase of the table and sees that no command is left
  out. Branch `docs-voice`.
- **Rule**: a list in the manual of what works needs a test that reads it. After retaking a picture, compare its
  caption with it.
