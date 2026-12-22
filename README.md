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
  installed. The `sbcl` cube opens the source of SBCL itself, if you have it.
- Bright gold cubes are the trail: the project you just came from, then the one
  before it. Click one to go back. The trail is also at the top of the window.
- Clicking a definition opens it in a new Emacs frame. Press `g` in the viewer
  after editing to read the source again.

### The source of SBCL

The viewer looks where the translations of the logical host `SYS` lead. SBCL
always has some, but they often name the machine it was built on. Put this in
`~/.sbclrc`, with the directory of the source for the version you run:

    (sb-ext:set-sbcl-source-location "/path/to/sbcl/")

It shows the files that this kind of machine is built from, more than 15,000
definitions, and takes 10 to 20 seconds to open the first time.

## Loading

A bar shows how far along a project is when opening it takes a while. `C-g`
cancels. Projects stay in memory until you leave the viewer, so opening one again
is quick. A project whose files have changed since is read again, and `g` reads
the one on screen again at any time.

## Checking the view against ASDF

The viewer reads `.asd` files without evaluating them, so it can't know what one
computes. When a file has something in it that the viewer can't be sure about, an
amber notice says that the view may differ from what ASDF loads, and gives a
reason. It stays until a Lisp that has evaluated the file has said what is right:

- `C-c e`, or a click on the notice, starts a separate Lisp that only evaluates
  the `.asd` file and those it depends on. It runs under the account set with
  `C-c u`. `C-g` stops it.
- A profile run (`C-c p`) tells the viewer in passing.
- So does a Lisp that the viewer is attached to, if it has the project already.
  It is only asked what it knows, and evaluates no `.asd` file for this.

The view then takes over the files, dependencies and features of that Lisp, and the
top right corner says what changed. The answer is used until the `.asd` file
changes. The notice is careful, so often the check finds no differences.

## Values of variables

Control-click a variable (`defparameter`, `defvar`, `defconstant` and the like)
to see its value in a running Lisp: the one you last chose for `C-c p`, or else
the viewer asks for one. The popup also has the declared type, if there is one,
and the type of the value. A click elsewhere or `C-g` closes it, and the wheel
scrolls it.

It is the global value, not one that a thread has bound for itself. The program
goes on meanwhile. Only the start of a very large value is shown, and printing
stops after five seconds. Printing uses the program's own `print-object` methods.

## Reading the source

`v` shows the selected definition in a popup: what kind it is and where, its
arguments, docstring and code. While it is open it follows the selection, so `C-n`
and `C-p` leaf through the project. `C-v`, `M-v` and the wheel scroll it. `v` again,
`C-g` or a click elsewhere closes it.

## Arranging the cloud

Drag a definition or cube to put it where you want it. A file, a package or a generic
function takes along what hangs from it. From then on nothing in that project drifts any
more. Each project opens again the way you left it, moved by hand or not. `o` arranges
the cloud anew, and asks first if you have moved something.

What is new in the source since then goes next to its file, and new cubes go to the edge.
In the views that show only a part, like `f` and `a`, things can be moved too, but that
lasts only as long as the view.

The places are kept in `~/.local/share/cloud-view/layouts/`, never in your projects, and
are written when you let go of something and when the viewer closes.

## Showing only a part

`f` shows only the selected definition or cube with what it uses and what uses it,
and hides everything else. `w` widens this circle by a step and `n` narrows it. Each
step goes on in the same direction: to what the used code uses, and to the users of
the users. `f` on another selection moves the circle there, and `f` on the same one,
or with nothing selected, shows the whole project again.

Lines from the selection, or from what the mouse is on, are green toward what it uses
and pink from what uses it.

Methods hang from their generic function, and using the function counts as using them.
A name that is only a local variable or function where it stands is not a use. The
viewer knows this from the standard binding forms, but not from other macros.

`c` shows the classes, conditions and structures as a tree instead: each is to the
right of its first superclass, and other superclasses are lines across. Superclasses
from other projects are blue, and a click opens them there. `c` again goes back.

`p` shows how the selection reaches another definition or a cube. Type its name or
click it. The shortest way there is numbered, everything else fades, and `C-n` and
`C-p` follow it. If there is only a way in the other direction, you get that. `p`
again hides it.

`u` marks definitions that nothing in the project refers to and that are not exported.
Those whose name is still somewhere in the files have another color, for example in a
string, a comment, or code that `#+` skips. These are
only hints: code can also be called by a name that is made at run time, from another
project, or from tests that are a system of their own. What macros other than the
standard ones define is left out, because it is often found in some other way.

`a` shows what could be affected by changing the selected definition, as rings around
it. Whatever uses it directly is closest, large and bright, and each step further is
smaller and dimmer. Tests are green, so you can see which to run after the change. Other
projects are cubes at the edge, with the number of their definitions that could be
affected. A click opens the project with those marked. `C-n` goes through everything,
closest first, and `a` again shows the whole project.

It looks in the projects you have opened and those on the list of `l`, in the systems
that lead from there to this one, and in this project's test system. Once `r` has run,
affected functions that no test reaches have a yellow ring, because a break there would
go unnoticed. All this is what could be affected, not what will break, and a call by a
name that is made at run time doesn't show.

`k` shows which package uses which. Each package is above what it uses, and lines are
thicker the more definitions are involved. Packages that need each other, directly or
around a corner, are red and stand in a ring. Selecting one says what it uses, what uses
it, and which tie in its ring is the loosest, so the easiest to cut. Lines from the
selection are green toward what it uses and pink from what uses it. For a project with
one package, `k` shows its files this way. `k` again shows the whole project.

`e` shows where conditions are signaled and which handlers could catch them. On the left
is what signals, in the middle the conditions, and on the right what handles them. What
nothing in the project could catch is red, and `C-n` goes through that first. Selecting
something says what goes there. It follows the calls in the source, through the project's
own macros and functions that wrap a handler around the code they are given, and knows
which condition inherits from which. A `handler-case` stops what it catches, and a
`handler-bind` lets it go on. Conditions that the Lisp itself or other projects signal
are not known, so a handler that seems to get nothing may be there for those. `e` again
shows the whole project.

`d` marks what was added or edited since a git commit, and in blue what uses that.
Choose a commit, branch or tag, or press `RET` for what is not committed yet. Each
definition is compared by itself, so moving or indenting one doesn't count. The echo
area names what was removed.

While something is marked, `C-n` and `C-p` go through the marked definitions, and the
same key hides the marks again.

`b` puts a bookmark on the selection, with a note if you like. Pressed again it
changes the note, and `x` removes the bookmark. Bookmarked definitions have a `*` before
their name, and the note is in the box beside the mouse and in the popup of `v`. `j`
lists the bookmarks of all projects, those of this one first. Type a part of a name or
a note, and it opens the project there. A bookmark stays with its definition when that
moves. Bookmarks are in `~/.local/share/cloud-view/bookmarks.sexp`, not in the project.

`s` finds a definition by name in many projects at once: all that you have opened since
the viewer started, and those on a list of your own. They need not be open. Type a part
of the name, and `RET` opens the project at the definition. The first search reads the
projects, and the rows appear as it goes. Later ones only read what has changed.

`l` opens a window to choose the list. It offers what is in Quicklisp's `local-projects`,
the libraries that Quicklisp has downloaded, and other systems that ASDF finds. Type a
part of a name to find one, and press `RET` or click to add or remove it. You can also
type or paste (`C-y`) several names or paths, with spaces, commas or line breaks between
them. `M-a` adds all rows shown, so `local M-a` adds all your local projects, and `M-d`
removes them. The list is in `~/.local/share/cloud-view/search-list.sexp`.

## Mouse

Drag to rotate, and drag with the right button to pan. A drag that starts on a node moves
that node instead: see [Arranging the cloud](#arranging-the-cloud). Zooming in with the wheel
also moves the view slowly until what you point at is in the middle. Zooming out
keeps the middle where it is, and `C-l` shows the whole project again. To change
the speed, set `ast-graph::*aim-speed*`.

## Keys

`?` lists them all in the window, and `C-h r` opens [help.html](help.html), a
page with all of them, in your web browser.

| Keys | |
|---|---|
| `C-x C-f` | open a project |
| `C-x b` | switch to a project on the trail |
| `M-,`, `C-x <right>` | back, forward |
| `C-x k` | close this project and go back |
| `C-n`, `C-p` | next, previous definition |
| `C-f`, `C-b` | next, previous cube |
| `RET` or `M-.` | open the selection |
| `C-s`, `C-r` | search by name |
| `s`, `l` | search many projects, choose which |
| `v` | show the arguments, docstring and code of the selection |
| `f`, `w`, `n` | show only what is around the selection, or all; widen, narrow |
| `b`, `x`, `j` | bookmark the selection with a note, remove that, go to a bookmark |
| `+`, `-` | show, hide the syntax tree of a definition |
| `c` | show which class inherits from which, or everything |
| `p` | show how the selection reaches another definition, or hide that |
| `u` | mark what nothing refers to, or hide that |
| `d` | mark what was added or edited since a commit, or hide that |
| `a` | show what a change to the selection could affect, or hide that |
| `k` | show which package uses which, or hide that |
| `e` | show where errors are signaled and what could catch them, or hide that |
| `o` | arrange the cloud anew |
| `m` | play a profile run back, or end that; `SPC` pauses it |
| `<`, `>` | play back slower, faster |
| `r` | run the tests and dim what they never reach, or hide that |
| `t` | show the calls of a function in a running Lisp, or stop that |
| `i` | save the view as a PNG image |
| `C-v`, `M-v`, `C-l` | zoom in, zoom out, fit |
| `C-c p`, `q` | profile, stop or hide the timings |
| `C-c e` | evaluate the `.asd` file in a separate Lisp, and correct the view |
| `C-c u` | choose the user account to profile this project under |
| `C-c m` | switch between CPU time and allocated memory |
| `C-c r`, `C-c z` | only recent time or all of it, count from zero |
| `C-x C-s`, `C-c o` | save timings, open saved ones |
| `C-c c` | compare with earlier timings, or stop comparing |
| `C-g` | cancel |
| `C-x C-c` | quit |

`ESC` works as Meta, as in Emacs, so it does not close the window.

## Saving an image

`i` saves what is on screen as a PNG file, for documentation for example. The toolbar,
other buttons and the line at the bottom are left out. Labels, legends, marks,
timings and open popups are in it, and the size is that of the window. The suggested
name is one that is free, in `~/Pictures` if there is such a directory. A file that
exists is never written over.

## Watching a function in a running Lisp

`t` shows the calls of the selected function as they happen, with their arguments,
results and time, in the Lisp that the viewer is attached to. If there is none yet,
it asks for one, as Control-click does. A click on a call shows all of it. Calls that
ended without returning are red. For a method, the calls of its generic function are
shown.

This puts a wrapper around the function in your running program. The wrapper is taken
away when you press `t` again, attach to another Lisp or quit, and also within about
15 seconds if the viewer is killed. The program itself sees to that. While it is there:

- Up to 100 calls are noted every 0.3 seconds, and the latest 200 are kept. The rest
  are only counted, so that a busy program is not held up much.
- Values are shortened, and objects are shown by their slots. Your `print-object`
  methods are not called.
- Calls that the compiler has inlined, or that a function makes to itself, may not show.
- Functions of Lisp itself, like `car`, can't be traced.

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
- `C-c m` switches the lines between CPU time and the memory that was allocated, in
  the same run. This works in a comparison and with saved timings too. Memory is
  what was allocated, also if it was freed since. It is sampled about every 512 KB,
  so what allocates little may not show, and it can slow a program that allocates a lot by up to about a third.
  The `C-c c` colors then mean less and more memory. Memory is measured only in a
  new Lisp: it works through SBCL's garbage collector, where a fault would end your
  running program. Timings saved before this existed have CPU time only.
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
- `C-c c` compares the timings with earlier ones, to see if a change helped. Choose
  the earlier ones among those saved, or both when none are on screen. Lines are blue
  where the later run is faster and orange where it is slower, and thicker the larger
  the change. Thin gray ones changed by no more than sampling varies by itself. The
  percentages are of the earlier run. When both ran the same tests or expression to
  the end, the times of one run are compared. Otherwise, only how each run divided its
  time can be, and the legend says so. `C-c c` again shows the plain timings.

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

### Playing a run back

`m` plays the last run back, or saved timings that you have opened: the lines show only
the time of a short stretch, which moves along, so you can see which code was busy when.
A bar at the bottom shows the whole run, with how much of this project was running, and
names what is busiest at the moment. Click it or drag along it to go to another time.
`SPC` pauses and goes on, `<` and `>` change the speed, and `m` again shows the total.
It starts at a speed at which the run takes between a few seconds and half a minute.

Times are exact to about half a second for a program that is idle in between, and better
for one that keeps busy. Of a run longer than ten minutes only the end can be played.
Timings saved before this existed don't have the order in time, and the viewer says so.
Playback shows CPU time only, not memory.

### What the tests reach

`r` runs the project's test suite in a new Lisp and dims the functions and methods that
it never reached. Those that ran are green, or yellow if only a part of their
expressions did. `C-n` and `C-p` go through the ones that were missed, and a
selected definition says how much of it ran. `r` again hides this. Instead of the test
suite you can type an expression, which is evaluated once.

For this, SBCL's `sb-cover` compiles the project so that it keeps track of what
runs. The compiled files stay apart from all others. Classes and variables keep their
usual colors, because there is nothing in them to run, and macros do unless the
tests have used one. A function that was inlined into the tests themselves counts as
missed. If a test fails, what was reached until then is shown, with the error.

### Running a project under another account

`C-c u` sets the user account that a new Lisp compiles and runs this project
under, for `C-c p`, `r` and `C-c e`. It is off to begin with, so a project runs under your own account. The
setting is in `CAST.sexp` next to the project's `.asd` file:

    (:PROFILE-USER "cloudview")

The viewer adds `CAST.sexp` to the `.gitignore` of the project's repository. If
the file can't be read, or the switch to the account fails, nothing is run. A Lisp
that is running already keeps its own account, whatever this says.

The viewer uses `sudo`, which has to allow it. To make an account called
`cloudview` on Linux, once, with your own name in place of `YOU`:

    sudo useradd --create-home --shell /usr/sbin/nologin cloudview
    echo 'YOU ALL=(cloudview) NOPASSWD: /usr/local/bin/sbcl' | sudo tee /etc/sudoers.d/cloud-view
    sudo chmod 440 /etc/sudoers.d/cloud-view
    sudo visudo -c

The path must be the one of the `sbcl` that runs the viewer. Then let the account
read, but not change, what it needs. `setfacl` is in the package `acl`:

    setfacl -m u:cloudview:x ~
    setfacl -R -m u:cloudview:rX ~/quicklisp
    setfacl -R -m u:cloudview:rX -m d:u:cloudview:rX /path/to/project

The first line lets the account pass through your home directory. It can then read
any file there that all users may read, if the directories on the way allow it.
Files that only you may read stay closed. Tests that write files into the project
fail under this account. It can still use the network.

## Emacs

Frames open with `emacsclient -c -n -a ""`. That uses your running Emacs if it
has a server (`M-x server-start`), and starts an Emacs daemon if not. To use
another command, set `ast-graph:*emacs-command*` or the environment variable
`CLOUD_VIEW_EMACS`, for example `CLOUD_VIEW_EMACS="emacs"`.

### From Emacs to the viewer

`emacs/cloud-view.el` has the other direction: with point in a definition, a key
shows it in the viewer. Put this in your init file, with the path of this repository
and a key you like:

    (autoload 'cloud-view-show "/path/to/cloud-view/emacs/cloud-view.el" nil t)
    (define-key lisp-mode-map (kbd "C-c v") #'cloud-view-show)

The viewer opens the project the file belongs to, from the `.asd` files beside or above
it, and selects the definition. If no viewer is running, Emacs offers to start one.
With several, the one that was started last gets the request.

Emacs sends only a line number, a name and a file, which the viewer looks up and never
evaluates. They go through a Unix socket in `~/.cache/cloud-view/viewer/`, a directory
that only your own account can open.

## The help page

`C-h r` opens it with `xdg-open` (`open` on a Mac). To use another browser, set
`ast-graph:*browser-command*` or the environment variable `CLOUD_VIEW_BROWSER`.
The page is made from the commands themselves. After changing one, run
`(ast-graph::write-help-file)`; the tests fail if the page is out of date.

## How it works

Projects are read as text and not loaded, so a project that doesn't compile can
still be viewed. What a name refers
to is worked out from the package definitions, which has limits: local
variables that macros of the project bind may count as uses, and packages created by
macros are not seen.

The viewer never evaluates anything it reads. That includes `#.`, `.asd` files,
`CAST.sexp`, saved timings, bookmarks, the search list, and what comes back from another Lisp. It reads
`defsystem` forms as data, so it can't know what an `.asd` file computes: where a
file name is computed it shows all the files it could be, and features that the
`.asd` file adds under some condition are left out. That is what the notice and
`C-c e` are for.

Code runs only when you ask for it, and never in the viewer's own Lisp:

| When | What runs | Where |
|---|---|---|
| `C-c p`, new Lisp | the project, its dependencies, their `.asd` files, and the tests or expression | a new process, under your account or the one set with `C-c u` |
| `r` | the project, its dependencies, their `.asd` files, and the tests or expression | the same |
| `C-c e` | the `.asd` files of the project and its dependencies | the same |
| `C-c p`, running Lisp | what `C-c p` runs in a new Lisp | that Lisp, under its account |
| Control-click on a variable | `src/value-printer.lisp`, and the program's `print-object` methods | that Lisp, under its account |
| `t` on a function | `src/tracer.lisp`, which wraps that function until you stop | that Lisp, under its account |
| opening a project while attached | `src/asdf-facts.lisp`, which looks at systems that are defined already | that Lisp, under its account |

When it starts, the viewer loads its own code and libraries, and your `~/.sbclrc`.

- `src/reader.lisp` reads source, keeping positions
- `src/system.lisp` finds systems and reads `.asd` files
- `src/project.lisp` finds definitions, dependencies, and what uses what
- `src/graph.lisp` builds the cloud and lays it out
- `src/app.lisp` holds the state and moves between projects
- `src/circle.lisp` shows a definition with only what is around it
- `src/marks.lisp` makes some definitions stand out, and `src/path.lisp` finds the way
  from one to another
- `src/keys.lisp` has the commands, chords and minibuffer
- `src/render.lisp`, `src/font.lisp`, `src/viewer.lisp` draw it and handle events
- `src/emacs.lisp` opens frames, `src/listen.lisp` shows what Emacs asks for, and `src/help.lisp` writes and opens the help page
- `src/compare.lisp` compares two profiles
- `src/coverage.lisp` marks what the tests reach
- `src/packages.lisp` shows which package uses which
- `src/layout.lisp` moves nodes, and keeps where they are
- `src/playback.lisp` plays a profile run back
- `src/errors.lisp` shows where conditions go
- `src/impact.lisp` shows what a change could affect, here and in other projects
- `src/profile.lisp` runs the profiler and reads its samples, and
  `src/profile-runner.lisp` is the part that runs in the other Lisp
- `src/check.lisp` corrects the view, and `src/asdf-facts.lisp` is the part that asks
  ASDF in the other Lisp
- `src/unused.lisp` marks what nothing refers to, and `src/changes.lisp` what git says is
  new
- `src/bookmarks.lisp` keeps bookmarks and notes
- `src/search.lisp` searches many projects, and keeps the list of them
- `src/classes.lisp` shows the inheritance of classes
- `src/image.lisp` saves the view as an image
- `src/preview.lisp` shows source
- `src/trace.lisp` shows calls, and `src/tracer.lisp` is the part that runs in the other Lisp
- `src/variable.lisp` shows values, and `src/value-printer.lisp` is the part that
  runs in the other Lisp

Run the tests with `(ql:quickload :cloud-view/tests)` and then
`(asdf:test-system :cloud-view)`.
