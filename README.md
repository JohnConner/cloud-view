# Cloud View

**A navigable 3D view of Common Lisp code.** Point it at a project and its packages,
files and definitions appear as a cloud, with a cube wherever the code crosses into a
dependency. Click a cube to go there, and a definition to edit it in Emacs. The same
picture shows where the time goes, what a change could break, and what the tests miss.

![Hunchentoot in the viewer: colored dots for its definitions, blue cubes for its dependencies](docs/pictures/project.png)

*[Hunchentoot](https://edicl.github.io/hunchentoot/), with its 421 definitions and 14 dependencies.*

**Developed by Claude**, Anthropic's AI, **with James as the driver**. See [Credits](#credits).

## Contents

- [Quick start](#quick-start)
- [Features](#features)
  - [Moving through code](#moving-through-code)
  - [Understanding structure](#understanding-structure)
  - [Judging a change](#judging-a-change)
  - [Measuring performance](#measuring-performance)
  - [Looking into a running Lisp](#looking-into-a-running-lisp)
  - [Finding and keeping things](#finding-and-keeping-things)
  - [Safety](#safety)
- [Keys](#keys)
- [Setup](#setup)
- [How it works](#how-it-works)
- [Credits](#credits)

The [manual](docs/manual.md) describes each feature in detail.

## Quick start

You need SBCL, Quicklisp and the SDL2 library (`libsdl2-2.0-0` on Debian and Ubuntu).
The first run downloads the Lisp libraries.

    ./cloud-view                     # choose a project in the window
    ./cloud-view hunchentoot         # an ASDF system
    ./cloud-view ~/lisp/my-project   # a directory, .asd file or .lisp file

or from Lisp:

    (asdf:load-asd "/path/to/cloud-view/cloud-view.asd")
    (ql:quickload :cloud-view)
    (ast-graph:view "hunchentoot")

Then:

1. Drag to rotate, and turn the wheel to zoom toward what you point at.
2. Click a dot to open that definition in Emacs, or a cube to open that dependency.
3. Press `?` for the keys, or `C-h r` for the same list in your web browser.

## Features

### Moving through code

- **One project at a time.** Only the project you chose is shown. Each dependency is a
  cube, tied to the definitions that use it.
- **A trail back.** Opening a cube makes that dependency the main view. The project you
  came from becomes a bright gold cube, and the trail is also at the top of the window.
- **Emacs keys** for everything, one chord for each command.
- **Editing in Emacs.** Clicking a definition opens it in an Emacs frame, and a key in
  Emacs shows the definition at point in the viewer.
- **Reading in place** (`v`). A popup has the arguments, docstring and code.
- **The source of SBCL** opens from its cube, like any other project.

![flexi-streams after coming from Hunchentoot, which is now a gold cube](docs/pictures/trail.png)

*flexi-streams, opened from Hunchentoot. The gold cube leads back. The amber notice is
explained under [Safety](#safety).*

![A popup with the docstring and code of a function](docs/pictures/source.png)

*`v` on a function of Hunchentoot.*

### Understanding structure

- **What is around a definition** (`f`): only what it uses and what uses it, as many
  steps out as you like.
- **The way from one definition to another** (`p`), numbered step by step.
- **Packages** (`k`): which one uses which, with circular ones in red and the loosest tie
  to cut. A project with one package shows its files this way.
- **Classes** (`c`): what inherits from what.
- **Conditions** (`e`): what signals them and which handlers could catch them.
- **Syntax trees** (`+`) of single definitions.
- **Your own layout.** Drag things where you want them, and each project opens again as
  you left it.

![Only start-output and what is one step away from it](docs/pictures/circle.png)

*`f`: what one function uses is green, and what uses it is pink.*

![A numbered path from split to create-matcher-aux](docs/pictures/path.png)

*`p`: how `split` reaches `create-matcher-aux` in CL-PPCRE.*

![The packages of Serapeum in layers](docs/pictures/packages.png)

*`k`: the packages of Serapeum, each above what it uses.*

![Conditions of Hunchentoot between what signals and what handles them](docs/pictures/conditions.png)

*`e`: signals on the left, conditions in the middle, handlers on the right. Red is what
nothing in the project could catch.*

![The classes of Hunchentoot as a tree](docs/pictures/classes.png)

*`c`: the classes of Hunchentoot.*

### Judging a change

- **Impact** (`a`): what could be affected by changing a definition, as rings around it,
  with the tests in green and other projects at the edge.
- **Changes since a commit** (`d`), definition by definition, with what uses them.
- **Test coverage** (`r`): what the test suite never reaches.
- **Unused definitions** (`u`): what nothing in the project refers to.

![Rings of definitions around create-scanner-aux](docs/pictures/impact.png)

*`a`: what a change to `create-scanner-aux` in CL-PPCRE could affect.*

![The definitions of CL-PPCRE in green, yellow and gray](docs/pictures/coverage.png)

*`r`: what CL-PPCRE's tests reach fully (green), partly (yellow) and never (dim).*

### Measuring performance

- **Profiling** (`C-c p`): runs the test suite, or an expression, and shows CPU time on
  the lines. More time makes a line brighter, more opaque and thicker, live while the
  code runs.
- **A new Lisp or a running one**: the one in your Emacs through SLIME or Sly, or any
  with a Swank server.
- **Memory** (`C-c m`): the same lines for what was allocated.
- **Following one call.** Clicking a definition scales the lines to the time beneath it.
- **Recent time only** (`C-c r`), and **counting from zero** (`C-c z`).
- **Saving** (`C-x C-s`), **opening** (`C-c o`) and **comparing** (`C-c c`) runs, to see if
  a change helped.
- **Playback** (`m`): the run again on a time bar, to see which code was busy when.

![CL-PPCRE with thick orange lines where time was spent](docs/pictures/profile.png)

*`C-c p`: where CL-PPCRE's test suite spends its time.*

![The same run, paused at two seconds, with a bar for the whole run](docs/pictures/playback.png)

*`m`: the same run, paused about two seconds in.*

### Looking into a running Lisp

- **Values of variables.** Control-click a variable for its value, its declared type and
  the type of the value.
- **Tracing** (`t`): the calls of a function as they happen, with arguments, results and
  time. The wrapper it needs is taken away again by itself.

### Finding and keeping things

- **Search in a project** (`C-s`, `C-r`), or **in many at once** (`s`). `l` chooses which,
  from Quicklisp's local projects and downloaded libraries.
- **Bookmarks with notes** (`b`), and a list of those of all projects (`j`).
- **Images** (`i`): saves the view as a PNG file.

### Safety

- **The viewer never evaluates what it reads**, `.asd` files included. Code runs only
  when you ask, and in another Lisp. The [table below](#what-runs-and-where) says exactly
  what and where.
- **A clear notice.** Where reading alone can't tell what ASDF would load, an amber
  notice says so until `C-c e` or a run has checked it.
- **Another user account** (`C-c u`) can run a project's code, set for each project.

## Keys

`?` lists them in the window, and `C-h r` opens [help.html](help.html). `ESC` works as
Meta, as in Emacs, so it does not close the window.

**Projects**

| Keys | |
|---|---|
| `C-x C-f` | open a project |
| `C-x b` | switch to a project on the trail |
| `M-,`, `C-x <right>` | back, forward |
| `C-x k` | close this project and go back |
| `g` | read the source again |

**Moving and finding**

| Keys | |
|---|---|
| `C-n`, `C-p` | next, previous definition |
| `M-<`, `M->` | first, last definition |
| `C-f`, `C-b` | next, previous cube |
| `RET` or `M-.` | open the selection |
| `C-s`, `C-r` | search by name |
| `s`, `l` | search many projects, choose which |
| `b`, `x`, `j` | bookmark the selection with a note, remove that, go to a bookmark |

**What is shown.** For the views and marks from `v` to `t`, the same key goes back.

| Keys | |
|---|---|
| `v` | the arguments, docstring and code of the selection |
| `f`, `w`, `n` | only what is around the selection; widen, narrow |
| `p` | how the selection reaches another definition |
| `k` | which package uses which |
| `c` | which class inherits from which |
| `e` | where errors are signaled and what could catch them |
| `a` | what a change to the selection could affect |
| `d` | what was added or edited since a commit |
| `u` | what nothing refers to |
| `r` | run the tests and dim what they never reach |
| `t` | the calls of a function in a running Lisp |
| `+`, `-` | show, hide the syntax tree of a definition |
| `C-v`, `M-v`, `C-l` | zoom in, zoom out, fit |
| `SPC` | freeze or resume the layout |
| `o` | arrange the cloud anew |

**Profiling**

| Keys | |
|---|---|
| `C-c p`, `q` | profile, stop or hide the timings |
| `C-c m` | switch between CPU time and allocated memory |
| `C-c r`, `C-c z` | only recent time or all of it, count from zero |
| `C-x C-s`, `C-c o` | save timings, open saved ones |
| `C-c c` | compare with earlier timings, or stop comparing |
| `m` | play the run back, or end that; `SPC` pauses it |
| `<`, `>` | play back slower, faster |
| `C-c u` | choose the user account to run this project under |

**Everything else**

| Keys | |
|---|---|
| `C-c e` | evaluate the `.asd` file in a separate Lisp, and correct the view |
| `i` | save the view as a PNG image |
| `M-x` | run a command by name |
| `C-g` | cancel |
| `C-x C-c` | quit |

## Setup

All of this is optional.

### Emacs

Frames open with `emacsclient -c -n -a ""`. That uses your running Emacs if it
has a server (`M-x server-start`), and starts an Emacs daemon if not. To use
another command, set `ast-graph:*emacs-command*` or the environment variable
`CLOUD_VIEW_EMACS`, for example `CLOUD_VIEW_EMACS="emacs"`.

#### From Emacs to the viewer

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

### The source of SBCL

The viewer looks where the translations of the logical host `SYS` lead. SBCL
always has some, but they often name the machine it was built on. Put this in
`~/.sbclrc`, with the directory of the source for the version you run:

    (sb-ext:set-sbcl-source-location "/path/to/sbcl/")

It shows the files that this kind of machine is built from, more than 15,000
definitions, and takes 10 to 20 seconds to open the first time.

### Another user account for running code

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

### Web browser

`C-h r` opens the help page with `xdg-open` (`open` on a Mac). To use another browser,
set `ast-graph:*browser-command*` or the environment variable `CLOUD_VIEW_BROWSER`.

### Where the viewer keeps its files

Bookmarks, saved timings, layouts and the search list are in `~/.local/share/cloud-view/`,
and compiled files in `~/.cache/cloud-view/`. Unless you give it a path there, the only things
it writes in your projects are `CAST.sexp` and its line in `.gitignore`, when you choose an account with `C-c u`.

## How it works

Projects are read as text and not loaded, so a project that doesn't compile can still be
viewed. What a name refers to is worked out from the package definitions, which has
limits: local variables that macros of the project bind may count as uses, and packages
created by macros are not seen.

The viewer never evaluates anything it reads. That includes `#.`, `.asd` files,
`CAST.sexp`, saved timings, bookmarks, the search list, and what comes back from another
Lisp. It reads `defsystem` forms as data, so it can't know what an `.asd` file computes:
where a file name is computed it shows all the files it could be, and features that the
`.asd` file adds under some condition are left out. That is what the notice and `C-c e`
are for.

### What runs, and where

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

### The source files

It is a native program in Common Lisp, drawn with SDL2 and OpenGL.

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

### Working on it

Run the tests with `(ql:quickload :cloud-view/tests)` and then
`(asdf:test-system :cloud-view)`.

The help page is made from the commands themselves. After changing one, run
`(ast-graph::write-help-file)`; the tests fail if the page is out of date.

`(ast-graph:visualize-file "file.lisp")` still shows the whole syntax tree of one file,
which is where this program began.

## Credits

- **Development: Claude**, Anthropic's AI, working through Claude Code. Claude designed
  and wrote the viewer, its tests and its documentation.
- **Driver: James**, who had the idea, chose what to build and how it should behave, and
  decided what went in.

It grew out of a viewer for the syntax tree of a single file, made with Google Gemini,
which is the first commit in the history.

The labels use the DejaVu Sans Mono font, under [its own license](assets/DejaVu-LICENSE.txt).
The pictures show the open-source libraries Hunchentoot, flexi-streams, CL-PPCRE and
Serapeum.
