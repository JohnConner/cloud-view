# <img src="assets/icon.png" width="40" alt=""> Cloud View

**A navigable 3D view of Common Lisp code.** Point it at a project and its packages,
files and definitions appear as a cloud, with a cube wherever the code crosses into a
dependency. Click a cube to go there, and a definition to edit it in Emacs. The same
picture shows where the time goes, what a change could break, and what the tests miss.

![Hunchentoot in the viewer: colored dots for its definitions, blue cubes for its dependencies](docs/pictures/project.png)

*[Hunchentoot](https://edicl.github.io/hunchentoot/), with its 421 definitions and 14 dependencies.*

**Developed by Claude**, Anthropic's AI, **with James as the driver**. See [Credits](#credits).

## Assumptions

Cloud View expects this of your computer.

| | Needed | Tried with |
|---|---|---|
| System | Linux with a desktop. Other systems are untested | Ubuntu 24.04 and 26.04, x86-64 |
| Lisp | SBCL with threads, as `sbcl` in your `PATH` | SBCL 2.2.9 on 24.04, 2.6.11 on 26.04 |
| Lisp libraries | Quicklisp, loaded by your SBCL init file. It downloads the libraries listed in `cloud-view.asd` on the first run | the distribution of 2026-11-29 |
| Drawing | SDL2 and OpenGL: the packages `libsdl2-2.0-0` and `libgl1`, and a graphics driver | SDL 2.30 and 2.32 |
| Editing | GNU Emacs 26.1 or later, with `emacsclient` | Emacs 29.3 and 30.2 |

On Ubuntu, this installs what is not Lisp:

    sudo apt install libsdl2-2.0-0 libgl1 emacs git xdg-utils

These settings are assumed too:

- **SBCL init file**: it loads Quicklisp, as `(ql:add-to-init-file)` arranges.
- **Emacs init file**: it has `(server-start)`, so that definitions open in the Emacs you
  are using. Without it, a separate Emacs daemon is started.
- **SLIME or Sly**, connected to an SBCL on the same computer, but only for profiling and
  looking into the Lisp of your Emacs.

Some features need more, and the rest works without it:

- Marking changes since a commit (`d`) needs `git`.
- The help page (`C-h r`) needs `xdg-open` and a web browser.
- Running code under another account (`C-c u`) needs `sudo` and the package `acl`. It was tried
  with the usual `sudo` 1.9 and with `sudo-rs` 0.2, which newer versions of Ubuntu have.
- Spoken commands (`C-c v`) need a microphone and a program that writes down speech. That is Parakeet
  with the library transcribe.cpp 0.6 (on Linux with x86-64, 800 MB), or `whisper-cli` with a model
  (150 MB), which Ubuntu 26.04 has as the package `whisper.cpp`. The viewer shows the commands that get
  either.
- Speaking to Claude needs Claude Code, as `claude` in your `PATH` or `~/.local/bin`, signed in once with `claude auth login`. Version 2.1.347 has
  the options that the viewer uses. It counts towards your Claude plan.
- Opening the `sbcl` cube needs the source of your version of SBCL.

No directory is written into the program. It asks the running SBCL and the desktop's
settings, as [Directories](#directories) explains.

## Contents

- [Assumptions](#assumptions)
- [Quick start](#quick-start)
- [Features](#features)
  - [Moving through code](#moving-through-code)
  - [Understanding structure](#understanding-structure)
  - [Judging a change](#judging-a-change)
  - [Measuring performance](#measuring-performance)
  - [Looking into a running Lisp](#looking-into-a-running-lisp)
  - [Finding and keeping things](#finding-and-keeping-things)
  - [Speaking to it](#speaking-to-it)
  - [Letting Claude drive](#letting-claude-drive)
  - [Safety](#safety)
- [Keys](#keys)
- [Setup](#setup)
- [How it works](#how-it-works)
- [Credits](#credits)

The [manual](docs/manual.md) describes each feature in detail.

## Quick start

With what is listed under [Assumptions](#assumptions) in place, go to the directory of this
repository. The first run takes longer, because it downloads and compiles the libraries.

    ./cloud-view                     # choose a project in the window
    ./cloud-view hunchentoot         # an ASDF system
    ./cloud-view ../my-project       # a directory, .asd file or .lisp file

or from an SBCL that was started there:

    (asdf:load-asd (truename "cloud-view.asd"))
    (ql:quickload :cloud-view)
    (ast-graph:view "hunchentoot")

To start it from anywhere, put a link to the script in a directory of your `PATH`, for
example the one that has `sbcl`:

    sudo ln -s "$PWD/cloud-view" "$(dirname "$(command -v sbcl)")/"

Then:

1. Drag to rotate, and turn the wheel to zoom. What you point at stays under the
   pointer.
2. Click a dot to open that definition in Emacs, a gray file dot to go into that file, or a
   cube to open that dependency.
3. Look at the lower left for what the colors of dots and lines mean.
4. Press `?` for the keys, or `C-h r` for the same list in your web browser.

## Features

### Moving through code

- **One project at a time.** Only the project you chose is shown. Each dependency is a
  cube, tied to the definitions that use it.
- **A steady zoom**, like in a map. What you point at stays where it is.
- **A legend** for every color of dot and line that is on screen.
- **A trail back.** Opening a cube makes that dependency the main view. The project you
  came from becomes a bright gold cube, and the trail is also at the top of the window.
  Opening a project that has nothing to do with them closes them, and asks first if a run or
  unsaved timings would be lost.
- **Emacs keys** for everything, one chord for each command.
- **Editing in Emacs.** Clicking a definition opens it in an Emacs frame, and a key in
  Emacs shows the definition at point in the viewer.
- **Reading in place** (`v`). A popup has the arguments, docstring and code.
- **The version that runs** is at the upper right and in the window's title, with its git
  commit. A `+` means that files were changed since. After an update, a viewer that was
  still open keeps showing the old one until it is started again.
- **The source of SBCL** opens from its cube, like any other project.

![flexi-streams after coming from Hunchentoot, which is now a gold cube](docs/pictures/trail.png)

*flexi-streams, opened from Hunchentoot. The gold cube and line lead back. The amber notice is
explained under [Safety](#safety).*

![A popup with the docstring and code of a function](docs/pictures/source.png)

*`v` on a function of Hunchentoot.*

### Understanding structure

- **Levels of detail** (`[` and `]`, or the buttons at the upper right): only packages and
  what connects them, then their files, then the definitions, then the forms in those. A
  line between two files stands for all uses, and is thicker for more of them.
- **Going into a file or a definition** (a click on a file, or `z`): only what is in it,
  from left to right, and `^` goes back out a level at a time.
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

![The packages of Eclector with lines between them](docs/pictures/level-packages.png)

![The packages and files of Eclector with lines between them](docs/pictures/level-files.png)

*`[` twice and `[` once: the packages of Eclector, and the files in them.*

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
- **Going down to the busy code.** Inside a file or a function (`z`), only what took time
  is shown. `h` brings back the rest. It goes on into other projects, which open on just
  the code that yours used.
- **Only the code that ran.** While timings are on screen, everything that took next to no
  time is left out, at the top level as well. A blue notice says so for as long as anything
  is hidden, and how much; `h` or a click on it brings the rest back.
- **Own time beside the total.** `tokens.lisp 29%, own 12%` means 29% with all it calls, and
  12% in its own code.
- **Recursion as one step.** Functions that call each other in a loop show as the one that
  they recurse on. A click shows the loop, with bright dotted curves back to where it begins.
- **Recent time only** (`C-c r`), and **counting from zero** (`C-c z`).
- **Saving** (`C-x C-s`), **opening** (`C-c o`) and **comparing** (`C-c c`) runs, to see if
  a change helped.
- **Only running the tests** (`C-c t`), to read what they say.
- **Playback** (`m`): the run again on a time bar, to see which code was busy when.

![34 definitions and cubes, with thick lines between the busiest](docs/pictures/top-level.png)

*The top level of Cloud View with timings. The other 1070 definitions and cubes took next to no
time and are left out.*

![The busy functions of project.lisp from left to right](docs/pictures/inside.png)

*Inside one file of Cloud View while it reads a project. The other 74 definitions and
cubes took next to no time and are left out.*

![What Cloud View calls in Eclector, from the gold cube to the busy files](docs/pictures/inside-dependency.png)

*One click further, in Eclector: only what that run used there. `^` leads back.*

![The functions of Eclector's reader that call each other in a loop](docs/pictures/recursion.png)

*Inside `read-maybe-nothing (recursive)`: the loop that reads nested lists, with dotted
curves back to where it begins, and at the right what it calls.*

![The busy part of CL-PPCRE, with thick orange lines where time was spent](docs/pictures/profile.png)

*`C-c p`: where CL-PPCRE's test suite spends its time.*

![The same run, paused partway, with a bar for the whole run](docs/pictures/playback.png)

*`m`: playing a run back, paused 0.98 seconds in.*

### Looking into a running Lisp

This works with the Lisp in your Emacs and any other SBCL with a Swank server, also a program
made with `save-lisp-and-die`. The manual says
[how to attach to one](docs/manual.md#attaching-to-a-running-lisp).

- **Values of variables.** Control-click a variable for its value, its declared type and
  the type of the value.
- **Tracing** (`t`): the calls of a function as they happen, with arguments, results and
  time. The wrapper it needs is taken away again by itself.

### Finding and keeping things

- **Search in a project** (`C-s`, `C-r`), or **in many at once** (`s`). `l` chooses which,
  from Quicklisp's local projects and downloaded libraries.
- **Bookmarks with notes** (`b`), and a list of those of all projects (`j`).
- **Images** (`i`): saves the view as a PNG file.

### Speaking to it

The viewer listens from the start while its window has the keyboard, once the speech program is there:

- **Commands** are set phrases, and need no word before them: "pan left", "pan right three times",
  "rotate ninety degrees", "rotate polar ninety degrees", "magnify three times", "magnify path reset",
  "focus on path reset", "edit file main", "get me a memory and CPU profile on file reader", "run the
  tests", "open project school tracker".
  Names are of any package, file, function, macro or variable. If several fit, or none quite does, a
  numbered list comes up, and you say the number. If something isn't a command, the line at the bottom says so in red.
- **"Claude"** comes before anything else: "Claude, what does this function do, and who calls it?" Claude Code
  looks at the viewer, drives it, and answers in a box. "Thanks" closes the box. "View command", or half a minute
  without a word, ends the talk.

A short pause ends what you say.

Parakeet, or Whisper if that isn't there, writes down what you say, on your own computer. Parakeet is
faster, and knows all names in the project. What you say to Claude is sent to Claude as
text, and so is what it looks at in the viewer. What you say without that word stays on your
computer, and does nothing unless all of it is a command. The microphone is closed while another
window has the keyboard. The line at the bottom shows who is listening, with tips on what to say moving by
beside it, and `C-c v` turns the microphone off and on. `C-c i`
chooses the microphone and sets the input volume, with a meter that shows whether you are heard. The
[manual](docs/manual.md#commands) lists all phrases.

### Letting Claude drive

Saying "Claude" lets it drive the viewer until you switch back. For Claude Code in a terminal, or any
other program that runs under your account, press `C-c d`:

    ./cloud-view --tell status
    ./cloud-view --tell magnify-on function path-reset
    ./cloud-view --tell rotate polar 90 degrees
    ./cloud-view --tell source

- **It sees** the project, the view, what is selected, a list of what is on screen, the code of
  each definition and file, and pictures of the window.
- **It drives** with a fixed list of commands: open a project, find something by name, pan,
  rotate, magnify, go in and out, open a file in Emacs, profile, run the tests and so on.
- **You keep the say.** A violet notice shows while this is on, with the last command. Another
  program can't press keys, have an expression evaluated, or answer when the viewer asks whether
  code may run. The [manual](docs/manual.md#letting-another-program-drive) has all of it.

### Safety

- **The viewer never evaluates what it reads**, `.asd` files included. Code runs only
  when you ask, and in another Lisp. The [table below](#what-runs-and-where) says exactly
  what and where.
- **A clear notice.** Where reading alone can't tell what ASDF would load, an amber
  notice says so until `C-c e` or a run has checked it.
- **A warning before code runs as you.** It says what would run and with what permissions.
  You can then set up another account, run it as yourself once or from now on, or leave it.
- **Another user account** (`C-c u`) can run a project's code, set for each project. The viewer
  shows the commands that create it, ready to copy, and checks that it works.

![The question before a profile run, in an amber box, with the choices below it](docs/pictures/permissions.png)

*`C-c p` on a project that has no other account.*

## Keys

`?` lists them in the window, and `C-h r` opens [help.html](help.html). `ESC` works as
Meta, as in Emacs, so it does not close the window.

**Projects**

| Keys | |
|---|---|
| `C-x C-f` | open a project, from a list of all that Quicklisp and ASDF find |
| `C-x b` | switch to a project on the trail |
| `M-,`, `C-x <right>` | back, forward |
| `C-x k` | close this project and go back |
| `g` | read the source again |

**Moving and finding.** The arrow keys do the same as `C-n`, `C-p`, `C-f` and `C-b`, and the
page keys the same as `C-v` and `M-v`.

| Keys | |
|---|---|
| `C-n`, `C-p` | next, previous definition |
| `M-<`, `M->` | first, last definition |
| `C-f`, `C-b` | next, previous cube |
| `RET` or `M-.` | open the selection: a definition in Emacs, a file or cube here |
| `C-s`, `C-r` | search by name |
| `s`, `l` | search many projects, choose which |
| `b`, `x`, `j` | bookmark the selection with a note, remove that, go to a bookmark |

**What is shown.** For the views and marks from `v` to `t`, the same key goes back.

| Keys | |
|---|---|
| `z`, `^` | go into the selected file or definition, go back out, also to the project before |
| `[`, `]` | less detail, more detail: packages, files, definitions, forms |
| `y` | the top level of the project again, from however far inside |
| `h` | inside or with timings, show or hide what took no time |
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
| `C-v`, `M-v`, `C-l` | magnify, zoom out, fit what is shown in the window |
| `SPC` | freeze or resume the layout |
| `o` | arrange the cloud anew |

**Profiling**

| Keys | |
|---|---|
| `C-c p`, `q` | profile, stop; then `q` hides the timings or shows them again |
| `C-c t` | run the test suite and show what it says |
| `C-c m` | switch between CPU time and allocated memory |
| `C-c r`, `C-c z` | only recent time or all of it, count from zero |
| `C-x C-s`, `C-c o` | save timings, open saved ones |
| `C-c c` | compare with earlier timings, or stop comparing |
| `m` | play the run back, or end that; `SPC` pauses it |
| `<`, `>` | play back slower, faster |
| `C-c u` | choose the user account to run this project under, or set one up |

**Everything else**

| Keys | |
|---|---|
| `C-c e` | evaluate the `.asd` file in a separate Lisp, and correct the view |
| `i` | save the view as a PNG image |
| `C-c v` | listen for commands and for "Claude", or turn the microphone off |
| `C-c i` | choose the microphone and set the input volume |
| `C-c d` | let other programs of yours, like Claude Code, see and drive the viewer, or stop that |
| `M-x` | run a command by name |
| `C-g` | cancel |
| `C-x C-c` | quit |

## Setup

All of this is optional.

### An icon in the dock and the applications

    ./cloud-view --install

This puts Cloud View among your applications, and the dock shows its icon while it runs,
however you started it. Right-click the icon there to pin it. The command writes one file,
`cloud-view.desktop`, among your own applications. It names the place of this repository, so
run it again after moving that. `./cloud-view --uninstall` removes the file.

### Emacs

Frames open with `emacsclient -c -n -a ""`. That uses your running Emacs if it
has a server (`M-x server-start`), and starts an Emacs daemon if not. To use
another command, set `ast-graph:*emacs-command*` or the environment variable
`CLOUD_VIEW_EMACS`, for example `CLOUD_VIEW_EMACS="emacs"`.

#### From Emacs to the viewer

`emacs/cloud-view.el` has the other direction: with point in a definition, a key
shows it in the viewer. Put this in your init file, with a key you like:

    (let ((program (executable-find "cloud-view")))
      (when program
        (autoload 'cloud-view-show
          (expand-file-name "emacs/cloud-view" (file-name-directory (file-truename program)))
          nil t)
        (define-key lisp-mode-map (kbd "C-c v") #'cloud-view-show)))

It finds this repository through the link in your `PATH` from [Quick start](#quick-start).

The viewer opens the project the file belongs to, from the `.asd` files beside or above
it, and selects the definition. If no viewer is running, Emacs offers to start one.
With several, the one that was started last gets the request.

Emacs sends only a line number, a name and a file, which the viewer looks up and never
evaluates. They go through a Unix socket in the viewer's cache directory, in a part of it
that only your own account can open.

### The source of SBCL

The viewer asks the running SBCL. First it looks where the translations of the logical
host `SYS` lead. SBCL always has some, but they often name the machine it was built on. If
there is no source there, it looks around the program and the library of the running SBCL,
in the directories above them, and in your home directory. In each of those it tries the
directory itself, `src` and `share`, and in them `sbcl-VERSION`, `sbcl` and `sbcl-source`.
A source that says it is of another version is not used.

If yours is somewhere else, tell SBCL in its init file, with your directory in place of
`DIRECTORY`:

    (sb-ext:set-sbcl-source-location DIRECTORY)

It shows the files that this kind of machine is built from, more than 15,000
definitions, and takes 10 to 20 seconds to open the first time.

### Another user account for running code

Code that runs under your own account can do whatever you can. Before `C-c p`, `C-c t`, `r` or `C-c e`
runs a project that way, the viewer warns you and asks. The first choice is to set up another
account for it:

1. Press RET on that choice, or press `C-c u` at any time, and give the account a name.
2. The viewer shows the commands to run, filled in for your computer and this project. Copy
   them with RET and paste them into a terminal. `sudo` asks for your password there. The
   viewer doesn't run them.
3. Back in the viewer, press RET again. It checks that the account works, remembers it for this
   project, and goes on with what you had started.

For the next project, choose the account there. If it can't read that project yet, the viewer
shows the commands again, and they add what is missing. `C-c u` also has the commands that
remove the account and all that belongs to it.

The [manual](docs/manual.md#running-code-under-another-account) shows the commands, and says what
the account can and can't do.

The setting is in `CAST.sexp` next to the project's `.asd` file:

    (:PROFILE-USER "cloudview")

The viewer adds `CAST.sexp` to the `.gitignore` of the project's repository. If the file can't
be read, or the switch to the account fails, nothing is run.

If you trust a project, you can say so in the same question, and the viewer doesn't ask about it
again. That is kept in the viewer's data directory and not in the project, so that no project
can say it of itself.

What the two accounts share for a run is in the directory for temporary files, which
`TMPDIR` names. If the other account can't get to that, nothing is run, and a message says so.

### Web browser

`C-h r` opens the help page with `xdg-open` (`open` on a Mac). To use another browser,
set `ast-graph:*browser-command*` or the environment variable `CLOUD_VIEW_BROWSER`.

### Directories

| What | Where it comes from |
|---|---|
| Where relative paths start | `*default-pathname-defaults*` of the running SBCL, which is the directory you started it in unless your init file changes it |
| Your home directory | `(user-homedir-pathname)` |
| SBCL and its source | the running SBCL, see [above](#the-source-of-sbcl) |
| Quicklisp | `ql:*quicklisp-home*` |
| The viewer itself | ASDF, or the script's own place |
| Bookmarks, saved timings, layouts, the search list, projects that may run as you, the speech models, whether to listen, the microphone and its volume | the data directory: `(uiop:xdg-data-home "cloud-view/")` |
| The entry among your applications, after `--install` | `(uiop:xdg-data-home "applications/")` |
| Compiled files, the sockets for Emacs and for programs that drive the viewer | the cache directory: `(uiop:xdg-cache-home "cloud-view/")` |
| Where images are suggested to go | the desktop's setting for pictures, `XDG_PICTURES_DIR` in `user-dirs.dirs`, or else your home directory |
| Temporary files | `(uiop:temporary-directory)`, which follows `TMPDIR` |

Evaluate one of the expressions in SBCL to see where that is for you. Unless you give a
path in one, the only things the viewer writes in your projects are `CAST.sexp` and its
line in `.gitignore`, when you choose an account with `C-c u`.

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

Code runs only when you ask for it, and never in the viewer's own Lisp. If it would run under
your account, the viewer asks once more, unless you have said that you trust the project:

| When | What runs | Where |
|---|---|---|
| `C-c p`, new Lisp | the project, its dependencies, their `.asd` files, and the tests or expression | a new process, under your account or the one set with `C-c u` |
| `r` | the project, its dependencies, their `.asd` files, and the tests or expression | the same |
| `C-c t` | the project, its dependencies, their `.asd` files, and the tests | the same |
| `C-c e` | the `.asd` files of the project and its dependencies | the same |
| `C-c p`, running Lisp | what `C-c p` runs in a new Lisp | that Lisp, under its account |
| Control-click on a variable | `src/value-printer.lisp`, and the program's `print-object` methods | that Lisp, under its account |
| `t` on a function | `src/tracer.lisp`, which wraps that function until you stop | that Lisp, under its account |
| opening a project while attached | `src/asdf-facts.lisp`, which looks at systems that are defined already | that Lisp, under its account |

A program that drives the viewer, or a spoken command, can start the first four, without an expression of its own. You
are then asked even about a project that you trust.

When it starts, the viewer loads its own code and libraries, and your SBCL init file.

### The source files

It is a native program in Common Lisp, drawn with SDL2 and OpenGL.

- `src/reader.lisp` reads source, keeping positions
- `src/system.lisp` finds systems and reads `.asd` files
- `src/project.lisp` finds definitions, dependencies, and what uses what
- `src/graph.lisp` builds the cloud and lays it out
- `src/app.lisp` holds the state and moves between projects
- `src/recursion.lisp` finds code that calls itself in a profile
- `src/inside.lisp` goes into a file or a definition
- `src/busy.lisp` leaves out what took no time at the top level
- `src/levels.lisp` shows only packages or files, or also the forms in definitions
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
- `src/version.lisp` finds out which version is running
- `src/account.lisp` asks before code runs as you, and sets up another account
- `src/bookmarks.lisp` keeps bookmarks and notes
- `src/projects.lisp` finds the projects that can be opened, and `src/closing.lisp` closes those
  that a new one has nothing to do with
- `src/search.lisp` searches many projects, and keeps the list of them
- `src/classes.lisp` shows the inheritance of classes
- `src/image.lisp` saves the view as an image
- `src/test-run.lisp` runs the tests and shows what they say
- `src/control.lisp` lets other programs see and drive the viewer, and `src/control-client.lisp` is
  what `--tell` runs
- `src/ticker.lisp` draws the state of the microphone and the moving tips in the line at the bottom
- `src/microphone.lisp` is the panel that chooses the microphone and the input volume
- `src/parakeet.lisp` has Parakeet write down what was said and tells it the names in the project, and
  `src/parakeet-helper.lisp` is the part that runs in a Lisp of its own with the library
- `src/whisper.lisp` does the same with Whisper, if Parakeet isn't there
- `src/voice.lisp` listens and finds out where it ends and who is spoken to, and `src/phrases.lisp` knows
  what that means
- `src/claude.lisp` runs Claude Code for a spoken request. `src/mcp-server.lisp`, with
  `src/json.lisp`, is the tool that it gets, and what `--mcp` runs
- `src/icon.lisp` draws the icon and makes the entry among the applications
- `src/preview.lisp` shows source
- `src/trace.lisp` shows calls, and `src/tracer.lisp` is the part that runs in the other Lisp
- `src/variable.lisp` shows values, and `src/value-printer.lisp` is the part that
  runs in the other Lisp

### Working on it

Run the tests with `(ql:quickload :cloud-view/tests)` and then
`(asdf:test-system :cloud-view)`. If a link in `local-projects` leads to another copy, put this directory
into `asdf:*central-registry*` before, or that copy is tested.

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
Nothing for speech comes with the viewer. If you get it, [transcribe.cpp](https://github.com/handy-computer/transcribe.cpp)
is under the MIT license, and the model [Parakeet TDT 0.6B v2](https://huggingface.co/nvidia/parakeet-tdt-0.6b-v2)
by NVIDIA under [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/), converted by handy-computer.
The pictures show the open-source libraries Hunchentoot, flexi-streams, CL-PPCRE, Serapeum
and Eclector, and Cloud View itself.
