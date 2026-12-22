# Cloud View

A 3D view of Common Lisp code. Point it at a project and it shows that
project's packages, files and definitions as a cloud, with a cube wherever the
code crosses into a dependency.

## Running it

    ./cloud-view                     # choose a project in the window
    ./cloud-view hunchentoot         # an ASDF system
    ./cloud-view ~/lisp/torta        # a directory, .asd file or .lisp file

or from Lisp:

    (asdf:load-asd "/path/to/cloud-view/cloud-view.asd")
    (ql:quickload :cloud-view)
    (ast-graph:view "hunchentoot")

It needs SBCL, Quicklisp and the SDL2 library (`libsdl2-2.0-0` on Debian and
Ubuntu). The first run downloads the Lisp libraries.

`(ast-graph:visualize-file "file.lisp")` still shows the whole syntax tree of
one file.

## What you see

- Dots are definitions, colored by kind. Blue lines tie them to their file and
  package. Green lines mean one uses the other.
- Dim blue cubes are dependencies, tied to the definitions that use them.
  Clicking one opens it in place of the current project. Cubes drawn as
  outlines have no source to open: they are part of the Lisp system, or not
  installed.
- Bright gold cubes are the trail: the project you just came from, then the one
  before it. Click one to go back. The trail is also at the top of the window.
- Clicking a definition opens it in a new Emacs frame. Press `g` in the viewer
  after editing to read the source again.

## Mouse

Drag to rotate, and drag with the right button to pan. Zooming in with the wheel
also moves the view slowly until what you point at is in the middle. Zooming out
keeps the middle where it is, and `C-l` shows the whole project again. To change
the speed, set `ast-graph::*aim-speed*`.

## Keys

`C-h b` lists them all in the window, and `C-h r` opens [help.html](help.html), a
page with all of them, in your web browser.

| Keys | |
|---|---|
| `C-x C-f` | open a project |
| `C-x b` | switch to a project on the trail |
| `M-,` or `C-x <left>`, `C-x <right>` | back, forward |
| `C-x k` | close this project and go back |
| `C-n`, `C-p` | next, previous definition |
| `TAB`, `S-TAB` (or `C-f`, `C-b`) | next, previous cube |
| `RET` or `M-.` | open the selection |
| `C-s`, `C-r` | search by name |
| `+`, `-` | show, hide the syntax tree of a definition |
| `C-v`, `M-v`, `C-l` | zoom in, zoom out, fit |
| `C-c p`, `q` | profile, stop or hide the timings |
| `C-c r`, `C-c z` | only recent time or all of it, count from zero |
| `C-x C-s`, `C-c o` | save timings, open saved ones |
| `C-g` | cancel |
| `C-x C-c` | quit |

`ESC` works as Meta, as in Emacs, so it does not close the window.

## Profiling

`C-c p` compiles the project on screen with debug information, runs it, and
shows where the CPU time went on the lines. A line gets brighter, more opaque
and thicker the more time was spent in that call, including everything called
from there. The percentages are shares of the time spent in this project and
what it calls. When something outside the project calls into it, the time is on
the line between that definition and its file.

The lines follow the code while it runs, updated about twice a second with the
totals so far. `C-g` or `q` stops a run and leaves its timings on screen, and `q`
then hides them. While timings are shown:

- Clicking a definition, or moving to it with the keys, scales the lines to the
  time spent beneath it. Clicking it again, or `RET`, opens it in Emacs. Click an
  empty spot or press `C-g` for the whole project.
- Opening a dependency shows the time that the project you came from spent in it,
  with lines from the gold cube to what it called. This works during a run too.
  `C-c p` there profiles the dependency by itself instead.
- `C-c r` switches between all the time so far and only the last five seconds,
  which shows what a long-running program is doing now. To change how far back
  it goes, set `ast-graph::*recent-seconds*`.
- `C-c z` counts from zero again. The program is not stopped or changed. After a
  run has ended, it clears the timings.
- `C-x C-s` saves the timings and `C-c o` opens saved ones, with their project.
  What is saved is all the time since the start or the last `C-c z`. A name goes
  to `~/.local/share/cloud-view/`, and a path with a `/` goes where it says. Saved
  timings are shown on the source as it is now, so definitions that have been
  renamed or removed since then are left out.

`C-c p` asks two questions, and `RET` twice takes the defaults:

1. Where to run. The default is a new Lisp, started for the purpose. The others
   are a Lisp that is running already: the one Emacs is connected to with SLIME
   or Sly, or any with a Swank server, by its port.
2. What to run. The default is the project's test suite. Otherwise type an
   expression, which is repeated for three seconds. In a running Lisp you can
   also type a number, to watch for that many seconds while you use the program,
   or `watch`, to do so until you stop it.

A running Lisp must be SBCL and on this machine. For Emacs, `emacsclient` must
reach your Emacs (`M-x server-start`). For any other, evaluate this in it first:

    (ql:quickload :swank)
    (swank:create-server :port 4005 :dont-close t)

Profiling there loads the project again, compiled with debug information, so
`defparameter`s go back to their initial values. Its test suite runs there too.
Compiled files go to `~/.cache/cloud-view`, apart from the usual ones.

Times come from sampling every 2 ms, so quick runs show little. Sampling pauses
for a moment at each update. Functions that the compiler inlined count as part of
their caller. Macros take no time when the program runs.

## Emacs

Frames open with `emacsclient -c -n -a ""`. That uses your running Emacs if it
has a server (`M-x server-start`), and starts an Emacs daemon if not. To use
another command, set `ast-graph:*emacs-command*` or the environment variable
`CLOUD_VIEW_EMACS`, for example `CLOUD_VIEW_EMACS="emacs"`.

## The help page

`C-h r` opens it with `xdg-open` (`open` on a Mac). To use another browser, set
`ast-graph:*browser-command*` or the environment variable `CLOUD_VIEW_BROWSER`.
The page is made from the commands themselves. After changing one, run
`(ast-graph::write-help-file)`; the tests fail if the page is out of date.

## How it works

Projects are read as text and not loaded (except by the profiler, in another
Lisp), so a project that doesn't compile
can still be viewed. (ASDF does evaluate the `.asd` files.) What a name refers
to is worked out from the package definitions, which has limits: a local
variable named like a function counts as a use of it, and packages created by
macros are not seen.

- `src/reader.lisp` reads source, keeping positions
- `src/project.lisp` finds definitions, dependencies, and what uses what
- `src/graph.lisp` builds the cloud and lays it out
- `src/app.lisp` holds the state and moves between projects
- `src/keys.lisp` has the commands, chords and minibuffer
- `src/render.lisp`, `src/font.lisp`, `src/viewer.lisp` draw it and handle events
- `src/emacs.lisp` opens frames, and `src/help.lisp` writes and opens the help page
- `src/profile.lisp` runs the profiler and reads its samples, and
  `src/profile-runner.lisp` is the part that runs in the other Lisp

Run the tests with `(ql:quickload :cloud-view/tests)` and then
`(asdf:test-system :cloud-view)`.
