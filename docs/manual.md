# Cloud View manual

How each part of the viewer behaves, in detail. The [README](../README.md) has an
overview, the setup and the table of keys, and says where the data and cache directories
[are](../README.md#directories).

## Contents

- [What you see](#what-you-see): [lines](#the-colors-of-lines), [notices](#notices), [version](#the-version)
- [Projects to open](#projects-to-open)
- [Loading](#loading)
- [Mouse](#mouse)
- [Levels of detail](#levels-of-detail)
- [Arranging the cloud](#arranging-the-cloud)
- [Reading the source](#reading-the-source)
- [Going into a file or a definition](#going-into-a-file-or-a-definition), and [recursion](#recursion)
- [Showing what is around a definition](#showing-what-is-around-a-definition)
- [The way from one definition to another](#the-way-from-one-definition-to-another)
- [Classes](#classes)
- [Packages](#packages)
- [Conditions and handlers](#conditions-and-handlers)
- [The impact of a change](#the-impact-of-a-change)
- [Definitions that nothing uses](#definitions-that-nothing-uses)
- [Changes since a commit](#changes-since-a-commit)
- [Going through what is marked](#going-through-what-is-marked)
- [Bookmarks](#bookmarks)
- [Searching many projects](#searching-many-projects)
- [Profiling](#profiling), and [playing a run back](#playing-a-run-back)
- [What the tests reach](#what-the-tests-reach), and [running them](#running-the-tests)
- [Attaching to a running Lisp](#attaching-to-a-running-lisp)
- [Attaching to a saved image](#attaching-to-a-saved-image)
- [Watching a function in a running Lisp](#watching-a-function-in-a-running-lisp)
- [Values of variables](#values-of-variables)
- [Running code under another account](#running-code-under-another-account)
- [Checking the view against ASDF](#checking-the-view-against-asdf)
- [Saving an image](#saving-an-image)
- [Letting another program drive](#letting-another-program-drive)
- [Speaking to it](#speaking-to-it)

## What you see

- **Dots** are definitions, colored by kind. Larger gray and white ones are files, packages
  and the project.
- **Dim blue cubes** are dependencies, tied to the definitions that use them. Clicking one
  opens it in place of the current project. Cubes drawn as outlines have no source to open:
  they are part of the Lisp system, or not installed. The `sbcl` cube opens the source of
  SBCL itself, if you have it.
- **Bright gold cubes** are the trail: the project you just came from, then the one before
  it. Click one to go back. The trail is also at the top of the window.

Clicking a definition opens it in a new Emacs frame. Press `g` in the viewer after editing to
read the source again. While timings are shown, clicks do more: see [Profiling](#profiling).

### The colors of lines

The legend at the lower left lists the lines that are on screen:

| Line | Meaning |
|---|---|
| Blue | belongs to its file, package or generic function |
| Green | one definition uses another |
| Violet | uses a dependency |
| Gold | the way you came |
| Orange, from thin and dark to thick and bright | time or memory, while timings are shown |
| Bright dotted curve | back to where a [loop](#recursion) begins |

Between packages or files, a green or violet line stands for all uses of the one by the
other, see [Levels of detail](#levels-of-detail).

At the definition that you point at or select, green leads to what it uses and pink to what
uses it. In the view of [classes](#classes), green means "inherits from". Views with colors of
their own, such as [packages](#packages), explain them at the top.

### Notices

- **Amber**, at the top: the view may differ from what ASDF loads. See
  [Checking the view against ASDF](#checking-the-view-against-asdf).
- **Violet**, at the lower right: other programs can drive the viewer. It has the last thing that
  one did, and a click stops it. See
  [Letting another program drive](#letting-another-program-drive).
- **In the line at the bottom**: the state of the microphone at the left, and tips on what to say, which
  move by at the right. See [The line at the bottom](#the-line-at-the-bottom).
- **Blue**, at the bottom: code that took next to no time is hidden, and `h` shows it. See
  [Going into a file or a definition](#going-into-a-file-or-a-definition).

### The version

The upper right corner and the window's title have the version and the git commit of the code
that runs, for example `0.2.0 3a51540`. A `+` after it means that files had been changed since
that commit. It is noted when the viewer starts, so after an update the old one stays there
until you start the viewer again.

## Projects to open

`C-x C-f` lists the projects that can be opened by name, and so does saying "open project". Type a part of the
name. A space does for a hyphen, and the name of the directory counts too. A path works for anything else.

The list has what this SBCL would find itself, in this order:

- what is in Quicklisp's `local-projects`, including links to directories elsewhere
- what you have opened from a path since the viewer started
- the libraries that Quicklisp has downloaded
- what ASDF finds in its other places: `asdf:*central-registry*`, and the
  [source registry](https://asdf.common-lisp.dev/asdf.html#Controlling-where-ASDF-searches-for-systems), which
  is `~/common-lisp`, `CL_SOURCE_REGISTRY` and ASDF's configuration files, among others.

A project in any other directory isn't found by name until you open it by its path once. To have it on the
list always, put a link to it into `local-projects`:

```sh
ln -s ~/code/my-project ~/quicklisp/local-projects/
```

The viewer looks in the background when it starts, when the list opens, and when a name isn't on it, so a new
project needs no restart. It only looks for files, and evaluates nothing. For that reason it leaves out entries
of `asdf:*central-registry*` that are expressions and not paths.

### What closes then

What you open from the graph, like the cube of a dependency, always goes on the trail. When you open a project
in another way, from the list, by voice, from a bookmark, a search or Emacs, or through another program, it is
compared with the one that the trail began with, and with those that you opened in such a way since. If one of
them needs it, or it needs one of them, directly or through others, the trail stays, and you can go back. The
tests of a project belong to it. If they have nothing to do with each other, the earlier project closes with its
whole trail. That both use the same library doesn't count, also while you look at that library. The source of
SBCL goes with every project.

Layouts are saved, and bookmarks stay. The viewer also lets go of the Lisp that it was attached to. If something
would be lost, it asks first: when a profile, a run of the tests or a trace is still going on, when timings are
in no file, or when what the tests reached is on hand. You can stay, save the timings and close, or just close.
`RET` alone stays. If the new project can't be opened, nothing closes. `s` still searches what was closed, but
has to read it again.

## Loading

A bar shows how far along a project is when opening it takes a while. `C-g`
cancels. Projects stay in memory until you leave the viewer or open an
[unrelated one](#what-closes-then), so opening one again is quick. A project whose files have changed since is read again, and `g` reads
the one on screen again at any time.

## Mouse

Drag to rotate, and drag with the right button to pan. A drag that starts on a node moves
that node instead: see [Arranging the cloud](#arranging-the-cloud). The wheel
zooms in and out like in a map: each step changes the size of the whole picture by the same
factor, and what you point at stays under the pointer. `C-v` and `M-v` zoom around the middle
of the window. Once you have zoomed, dragging turns the cloud around what is in the middle
of the window. `C-l` fits everything that is shown into the window again. To change how much a step zooms, set
`ast-graph::*zoom-step*`.

## Levels of detail

`[` shows less detail of a project and `]` shows more. The buttons at the upper right do the
same, and go straight to a level:

| Level | What is on screen |
|---|---|
| Packages | the packages of the project, its dependencies, and which uses which |
| Files | the files in the packages too, and which file uses which |
| Definitions | the definitions in the files. A project opens like this |
| Forms | the outermost forms in each definition, without its name and parameters |
| Forms, 2 deep | the forms inside those too, and so on with each `]` |

This is not the zoom of the wheel, which enlarges what is there.

- **Lines** between packages or files stand for all uses of the one by the other, and are
  thicker the more there are. Select one, or point at it, to see which way they go. The line
  at the bottom then has the numbers, like `uses base 22, readtable 5; used by simple 3`. A
  package without a number is only named in the package definition.
- **The selection** goes along: with less detail it is the file or package that it is in, and
  with more detail it is again what you had selected.
- **`C-s`** searches all of the project at each level. When it finds a definition, the
  definitions show.
- **With timings** each level shows only what took time, and `h` shows the rest. A package or
  file has the time of all that is in it.
- **Forms** are limited to 4000 at once. Where that isn't enough, the file of the selection
  comes first, and the line at the bottom says how many definitions have theirs. `+` shows
  all of one definition, down to the names in it.
- From a file, a definition or another partial view, `[` goes back to the whole
  project, which is also where the buttons are.
- A project with one file has no level for files.
- Things can be moved at each level, but only the places at the level of definitions are
  kept. The other levels don't change those.

The [view of packages](#packages) with `k` answers another question: it draws the packages in
layers, and shows circles and where to cut them.

## Arranging the cloud

Drag a definition or cube to put it where you want it. A file, a package or a generic
function takes along what hangs from it. From then on nothing in that project drifts any
more. Each project opens again the way you left it, moved by hand or not. `o` arranges
the cloud anew, and asks first if you have moved something.

What is new in the source since then goes next to its file, and new cubes go to the edge.
In the views that show only a part, like `f` and `a`, things can be moved too, but that
lasts only as long as the view.

The places are kept in `layouts` in the viewer's data directory, never in your projects, and
are written when you let go of something and when the viewer closes.

## Reading the source

`v` shows the selected definition in a popup: what kind it is and where, its
arguments, docstring and code. While it is open it follows the selection, so `C-n`
and `C-p` leaf through the project. `C-v`, `M-v` and the wheel scroll it. `v` again,
`C-g` or a click elsewhere closes it.

## Going into a file or a definition

A click on a file, or `RET` on it, shows only what is in that file. `z` does the same for
a selected definition, with what it uses directly. `^` goes back out, one level at a time,
to the same view as before. The names at the top say where you are.

The drawing reads from left to right: each definition is to the right of what uses it.
What leads out of the file ends in the last column, at the other file or the cube of the
other project, and a click goes on there. Another project opened this way shows only what
the one you came from uses in it: those definitions, and the files that they lead to. `^`
there goes back to where you were before.

`y` goes back to the top level of the project, from however far inside. `z` with nothing
selected shows the files of the project, and which leads to which.

While timings are shown:

- Only what took at least 0.5% of the time is there, with the busiest at the top. `h`
  shows everything, and `h` again only the busy code. Where nothing took that long,
  everything is there from the start.
- A blue notice at the bottom says that unused code is hidden and how much of it, for as long
  as any is. A click on it does the same as `h`. While all of it is shown, a grey one says so.
- The top level is the same: once there are timings, the cloud has only the definitions and
  cubes that took time, and their files, spread out to fill the window. `h` there brings the
  rest back, and `q` hides the timings and shows the whole cloud. `C-s` also finds code that is
  not there, and shows it. Moving nodes there is not kept, as it is in the whole cloud.
- In a file, the shares are of the whole time. In a definition, they are of the time
  beneath it.
- The first number beside a name is the time spent there **with all that it calls**, so
  these numbers overlap and don't add up to 100%. `own` is the time in that code itself,
  including what it uses of the Lisp system, and these do add up, apart from what is left
  out and what other projects took. `own` is missing where it is less than half a percent.
- A click on a definition, or `RET`, goes into it if it calls something that took time.
  Otherwise, and on the definition that you are in, it opens Emacs.
- During a run, code that gets busy is added.
- Going into something that you came through already goes back to it.

Without timings, a click on a definition opens it in Emacs as always.

### Recursion

With timings, code that calls itself is marked `(recursive)`. That comes from what ran, not
from reading the source: a definition was called again before its first call returned.

Often it does so through others, `a` calling `b` and `b` calling `a`, maybe across files.
Such a loop is shown as one name with a small dotted ring, that of the function it recurses
on, instead of leading from file to file and back. A loop within one file is one name inside
that file. Its numbers are those of the whole loop. A function that calls itself directly has
the ring, too.

A click on it shows the loop itself: the functions in it from left to right, each with its
time, or memory after `C-c m`, and in the last column what they call outside it. **Bright
dotted curves lead back to where the loop begins**, from each function that starts it again.
Other lines that lead back within the loop are left out. The line at the top says how many
functions are in the loop and how deep it went. `h` shows the files and functions without
loops.

In the loop, a click on a function shows what it calls, with the numbers, if that includes
something outside the loop. Otherwise the click opens it in Emacs. What is marked
`(in the loop)` there leads back to the drawing of the loop, never around once more.

`(loop)` instead of `(recursive)` means that following the calls leads back, but nothing was
seen to be called again before it returned. That is so when a function gives another one a
lambda, which that calls.

Files that use each other don't lead around either: what is used from a file that you came
through shows as itself and not as that file.

A function that only calls a local function of its own again and again is not marked.
Timings saved by an earlier version don't have all that this needs. A yellow note at the top
says so. Run them again to see it.

## Showing what is around a definition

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

## The way from one definition to another

`p` shows how the selection reaches another definition or a cube. Type its name or
click it. The shortest way there is numbered, everything else fades, and `C-n` and
`C-p` follow it. If there is only a way in the other direction, you get that. `p`
again hides it.

## Classes

`c` shows the classes, conditions and structures as a tree instead: each is to the
right of its first superclass, and other superclasses are lines across. Superclasses
from other projects are blue, and a click opens them there. `c` again goes back.

## Packages

`k` shows which package uses which. Each package is above what it uses, and lines are
thicker the more definitions are involved. Packages that need each other, directly or
around a corner, are red and stand in a ring. Selecting one says what it uses, what uses
it, and which tie in its ring is the loosest, so the easiest to cut. Lines from the
selection are green toward what it uses and pink from what uses it. For a project with
one package, `k` shows its files this way. `k` again shows the whole project.

## Conditions and handlers

`e` shows where conditions are signaled and which handlers could catch them. On the left
is what signals, in the middle the conditions, and on the right what handles them. What
nothing in the project could catch is red, and `C-n` goes through that first. Selecting
something says what goes there. It follows the calls in the source, through the project's
own macros and functions that wrap a handler around the code they are given, and knows
which condition inherits from which. A `handler-case` stops what it catches, and a
`handler-bind` lets it go on. Conditions that the Lisp itself or other projects signal
are not known, so a handler that seems to get nothing may be there for those. `e` again
shows the whole project.

## The impact of a change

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

## Definitions that nothing uses

`u` marks definitions that nothing in the project refers to and that are not exported.
Those whose name is still somewhere in the files have another color, for example in a
string, a comment, or code that `#+` skips. These are
only hints: code can also be called by a name that is made at run time, from another
project, or from tests that are a system of their own. What macros other than the
standard ones define is left out, because it is often found in some other way.

## Changes since a commit

`d` marks what was added or edited since a git commit, and in blue what uses that.
Choose a commit, branch or tag, or press `RET` for what is not committed yet. Each
definition is compared by itself, so moving or indenting one doesn't count. The echo
area names what was removed.

## Going through what is marked

While something is marked, `C-n` and `C-p` go through the marked definitions, and the
same key hides the marks again.

## Bookmarks

`b` puts a bookmark on the selection, with a note if you like. Pressed again it
changes the note, and `x` removes the bookmark. Bookmarked definitions have a `*` before
their name, and the note is in the box beside the mouse and in the popup of `v`. `j`
lists the bookmarks of all projects, those of this one first. Type a part of a name or
a note, and it opens the project there. A bookmark stays with its definition when that
moves. Bookmarks are in `bookmarks.sexp` in the viewer's data directory, not in the project.

## Searching many projects

`s` finds a definition by name in many projects at once: all that you have opened since
the viewer started, and those on a list of your own. They need not be open. Type a part
of the name, and `RET` opens the project at the definition. The first search reads the
projects, and the rows appear as it goes. Later ones only read what has changed.

`l` opens a window to choose the list. It offers what is in Quicklisp's `local-projects`,
the libraries that Quicklisp has downloaded, and other systems that ASDF finds. Type a
part of a name to find one, and press `RET` or click to add or remove it. You can also
type or paste (`C-y`) several names or paths, with spaces, commas or line breaks between
them. `M-a` adds all rows shown, so `local M-a` adds all your local projects, and `M-d`
removes them. The list is in `search-list.sexp` in the viewer's data directory.

## Profiling

`C-c p` compiles the project on screen with debug information, runs it, and
shows where the CPU time went on the lines. A line gets brighter, more opaque
and thicker the more time was spent in that call, including everything called
from there. The percentages are shares of the time spent in this project and
what it calls. When something outside the project calls into it, the time is on
the line between that definition and its file.

The lines follow the code while it runs, updated about twice a second with the
totals so far. `C-g` or `q` stops a run and leaves its timings on screen. After
that, `q` hides them, and `q` once more shows them again. Within two seconds after a run has
ended by itself, `q` only says so, in case you meant to stop it. A stop before any of the
project's code was seen running leaves no timings. While timings are shown:

- At the top level, clicking a definition, or moving to it with the keys, scales the lines
  to the time spent beneath it. Clicking it again, or `RET`, opens it in Emacs. Click an
  empty spot or press `C-g` for the whole project.
- Clicking a file goes into it and shows only its code that took time. See
  [Going into a file or a definition](#going-into-a-file-or-a-definition).
- Opening a dependency shows the time that the project you came from spent in it, and
  only the code that took it, from the gold cube on. This works during a run too.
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
  to the viewer's data directory, and a path with a `/` goes where it says. Saved
  timings are shown on the source as it is now, so definitions that have been
  renamed or removed since then are left out.
- `C-c c` compares the timings with earlier ones, to see if a change helped. Choose
  the earlier ones among those saved, or both when none are on screen. Lines are blue
  where the later run is faster and orange where it is slower, and thicker the larger
  the change. Thin gray ones changed by no more than sampling varies by itself. The
  percentages are of the earlier run. When both ran the same tests or expression to
  the end, the times of one run are compared. Otherwise, only how each run divided its
  time can be, and the legend says so. `C-c c` again shows the plain timings.

`C-c p` asks two questions, and `RET` twice takes the defaults. If the code would then run
under your own account, it [asks about that](#the-question-before-a-run), too:

1. Where to run. The default is a new Lisp, started for the purpose. The others
   are a Lisp that is running already: the one Emacs is connected to with SLIME
   or Sly, or any with a Swank server, by its port.
2. What to run. The default is the project's test suite. Otherwise type an
   expression, which is repeated for three seconds. In a running Lisp you can
   also type a number, to watch for that many seconds while you use the program,
   or `watch`, to do so until you stop it.

[Attaching to a running Lisp](#attaching-to-a-running-lisp) says how to get one ready.
Profiling there loads the project again, compiled with debug information, so
`defparameter`s go back to their initial values. Its test suite runs there too.
Compiled files go to the viewer's cache directory, apart from the usual ones.
If a file doesn't compile, a popup shows what the compiler said.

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

## What the tests reach

`r` runs the project's test suite in a new Lisp and dims the functions and methods that
it never reached. Those that ran are green, or yellow if only a part of their
expressions did. `C-n` and `C-p` go through the ones that were missed, and a
selected definition says how much of it ran. `r` again hides this. Instead of the test
suite you can type an expression, which is evaluated once.

For this, SBCL's `sb-cover` compiles the project so that it keeps track of what
runs. The compiled files stay apart from all others. Classes and variables keep their
usual colors, because there is nothing in them to run, and macros do unless the
tests have used one. A function that was inlined into the tests themselves counts as
missed. If a test fails, what was reached until then is shown, with the error. If the tests
never started, because one of their files didn't compile, nothing is marked, and a popup has
what the compiler said.

## Running the tests

`C-c t` runs the test suite in a new Lisp without measuring anything, and shows the end of what it
printed in a popup. The title says how many tests failed if the output does, in one of the ways
that the usual test libraries have. Otherwise it only says that they ran to the end, and what
they printed has to tell. `C-g` stops the run.

## Attaching to a running Lisp

There is no command for this alone. The viewer asks which Lisp to use the first time
that you do something that needs one, and stays with it. It must be SBCL and on this
computer.

1. **Get the Lisp ready.** For the one that Emacs has with SLIME or Sly, `emacsclient` must
   reach your Emacs, so evaluate `(server-start)` there unless your init file does. In any
   other, start a Swank server, on another port if 4005 is taken:

        (ql:quickload :swank)
        (swank:create-server :port 4005 :dont-close t)

2. **Load your project in it**, if it isn't there yet, for example with
   `(ql:quickload "my-project")`.
3. **Open the project in the viewer**, and do one of these:
   - Control-click a variable to see its [value](#values-of-variables).
   - Select a function and press `t` to [watch its calls](#watching-a-function-in-a-running-lisp).
     `t` again stops that.
   - Press `C-c p` to [profile](#profiling) it.
4. **Say which Lisp**: choose the one in Emacs, or type the port, such as `4005`.

To change to another Lisp, press `C-c p` and choose that one.

Control-click is the gentlest first try, because it only reads the value. `t` puts a wrapper
around the function until you stop. `C-c p` changes the most: it loads the project again, so
`defparameter`s go back to their initial values, and then runs the test suite unless you
answer its second question. `watch`, or a number of seconds, only follows what the program
does by itself, but the project is loaded again for that too.

## Attaching to a saved image

The viewer can't open a file made with `save-lisp-and-die`. Start it, and then attach to it
by its port like any other running Lisp. A Swank server doesn't survive saving, so one has to
be started each time. Save from an SBCL in a terminal and not from SLIME, because SBCL can't
save itself while other threads run, and Swank has some.

**An image that starts at a REPL** needs the same version of `sbcl` that saved it:

    sbcl --core my-image.core

Then start Swank at its prompt. The first line isn't needed if Swank was loaded before saving:

    (ql:quickload :swank)
    (swank:create-server :port 4005 :dont-close t)

**A program with a start function of its own** has no prompt, so put Swank into it. Load
your project, Swank and SBCL's profiler, and then save it with a function that starts the
server before the program:

    (ql:quickload '("my-project" "swank"))
    (require :sb-sprof)                      ; for C-c p

    (defun main ()
      (swank:create-server :port 4005 :dont-close t)
      (my-project:run))                      ; your program's own entry point

    (sb-ext:save-lisp-and-die "my-app" :executable t :toplevel #'main)

- Without `sb-sprof` in it, Control-click and `t` work, but `C-c p` usually doesn't: such a
  program often can't find what comes with SBCL. For a program that is saved already,
  starting it with `SBCL_HOME` set to the library directory of the same SBCL helps too. In
  that SBCL, `(sb-int:sbcl-homedir-pathname)` says where that is.
- The project's source must be on this computer, to open it in the viewer. `C-c p` loads the
  project from there, also if the image was made without ASDF. What the project depends on
  must be in the image, or where its ASDF can find it.
- **Leave Swank out of anything you release.** Whoever can connect to that port can run any
  code in the program. Swank listens only on this computer unless told otherwise, but that
  still lets in every account and program on it.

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

## Values of variables

Control-click a variable (`defparameter`, `defvar`, `defconstant` and the like)
to see its value in a running Lisp: the one you last chose for `C-c p`, or else
the viewer asks for one. The popup also has the declared type, if there is one,
and the type of the value. A click elsewhere or `C-g` closes it, and the wheel
scrolls it.

It is the global value, not one that a thread has bound for itself. The program
goes on meanwhile. Only the start of a very large value is shown, and printing
stops after five seconds. Printing uses the program's own `print-object` methods.

## Running code under another account

Opening a project and looking around in it never runs its code. `C-c p`, `C-c t`, `r` and `C-c e` do, in
another Lisp. That Lisp has your permissions, unless the project has an account of its own.

### The question before a run

Without another account, the viewer asks before each run, with these choices:

- **Set up another account for it.** See below. If the account is there already, this says
  **Run it as the account** instead, and checks first that it can.
- **Run it as me, this once.**
- **Run it as me from now on: I trust it.** The viewer doesn't ask about this project again. You
  trust what it depends on with that, too, and what is added to it later.
- **Don't run it**, or `C-g`.

`C-c u` shows who runs the project now and changes it, back to asking each time as well.

A Lisp that is running already keeps the permissions of whoever started it, and an account from
`C-c u` changes nothing there. Profiling in one asks a question of its own. For code that you
don't trust, use a new Lisp.

### Setting up the account

Choose it in the question or with `C-c u`, and take the suggested name with `RET`. The viewer
shows the commands with the names on your computer. The first choice copies them. Paste them
into a terminal, all at once.

![The commands in a popup, with the choices to copy them and to check the account below](pictures/account.png)

They look like this, with the names on your computer in place of the words in capitals:

    sh /dev/fd/3 3<<'CLOUD_VIEW'
    set -e
    command -v setfacl > /dev/null || { echo 'First run: sudo apt install acl'; exit 1; }
    trap 'test $? = 0 || echo "STOPPED: the last step failed, and nothing after it was done."' EXIT
    account=cloudview

    # 1. The account. It has no password, and nobody can log in to it.
    id "$account" > /dev/null 2>&1 ||
      sudo useradd --system --user-group --create-home \
           --shell "$(sudo sh -c 'command -v nologin')" "$account"

    # 2. Let you run SBCL as that account without a password, and nothing else.
    rule=$(mktemp)
    echo 'YOU ALL=(cloudview) NOPASSWD: SBCL' > "$rule"
    sudo visudo -cf "$rule" > /dev/null
    rules=$(sudo env LC_ALL=C visudo -c | sed -n '1s/: parsed OK$//p').d
    test -d "$rules"
    sudo install -o root -g root -m 440 "$rule" "$rules/cloud-view-$account"
    rm "$rule"
    sudo visudo -c > /dev/null

    # 3. Let it read the project and the libraries, but change nothing.
    setfacl -m "u:$account:rX" QUICKLISP
    setfacl -m "u:$account:rX" PROJECT

    # 4. Let it pass through the directories above those without seeing what is in them,
    #    and close everything else there.
    entry() { getfacl -cpE -- "$1" 2> /dev/null | sed -n "s/^user:$2://p"; }
    pass() {
      case "$(entry "$1" "$account")" in ??x) ;; *) setfacl -m "u:$account:x" -- "$1" ;; esac
      test "$(entry "$1" "$account")" = --x || return 0
      find "$1" -mindepth 1 -maxdepth 1 ! -type l -user "$(id -u)" -exec sh -c '
        for path do
          getfacl -cp -- "$path" | grep -q "^user:$0:" ||
            setfacl -n -m "u:$0:---" -- "$path" 2> /dev/null || setfacl -m "u:$0:---" -- "$path"
        done' "$account" {} +
    }
    pass HOME
    pass DIRECTORY

    echo "Done. Go back to Cloud View and let it check the account."
    CLOUD_VIEW

What they do:

1. They make an account that nobody can log in to. It is in no group of yours.
2. They let you start SBCL, and only SBCL, as that account without a password. The rule is
   checked before it is put in place, because a broken one would stop `sudo` from working.
3. They let the account read the project and Quicklisp. If files in there are closed to other
   accounts, each one is opened for this account, and that includes any with passwords in them.
4. They let it pass through the directories on the way, like your home directory, without
   listing them. Everything else directly in those is closed to it.

Then choose **I have run them: check the account**. The viewer starts SBCL under the account
and looks whether it can read what the project needs. If something is missing, it says what,
and shows the commands again. Doing them twice does no harm.

The account has its own home directory, where its compiled files go. The first run takes longer,
because it compiles the libraries for itself.

### What the account can and can't do

It can't change your files, and it can't read what is elsewhere in your home directory. But it
is no complete cage:

- It can use the network, and it can read the project and send it somewhere.
- It can read what every account on the computer can read, for example in the directory for
  temporary files.
- It can connect to servers on this computer. **A Swank server that is open runs whatever it is
  sent, with your permissions.** Don't leave one open while you run code that you don't trust.
- It keeps the access to each project that you have set up for it. So code of one project can
  read the others that use the same account. Give a project a name of its own for the account
  if that matters.
- What you add later directly to your home directory isn't closed to it until you do the
  commands again. It can't list the directory, but it could guess a name.
- It can use as much of the processor and memory as you can.

Tests that write files into the project fail under this account.

### Removing it

**Remove the account** in `C-c u`, or **Copy the commands that undo all of this** below the
commands, copies what takes everything back: the rule, the access to files in all projects, and
the account with its home directory. Projects that are set to run as that account don't run
after this, until you choose something else with `C-c u`.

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

## Saving an image

`i` saves what is on screen as a PNG file, for documentation for example. The toolbar,
other buttons and the line at the bottom are left out. Labels, legends, marks,
timings and open popups are in it, and the size is that of the window. The suggested
name is one that is free, in your desktop's directory for pictures if it has one. A file that
exists is never written over.

## Letting another program drive

Another program under your account, like Claude Code, can see what the viewer shows and drive it.
That is off until you turn it on with `C-c d`, and `C-c d` or closing the viewer ends it. Saying
"Claude" turns it on too, until you are done [speaking](#speaking-to-it) to Claude. As long as it is
on, a violet notice says so. If several viewers have it on, the one where you turned it on last is
driven.

The other program runs `cloud-view --tell` with a command and perhaps an argument. It prints the
answer, and ends with 0 if that went well, with 1 if not, and with 2 if no viewer lets itself be
driven. `cloud-view --tell help` lists all commands.

| To look | |
|---|---|
| `status` | the project, the view, the selection, timings, and what goes on |
| `list [TEXT]` | what is on screen: kind, name, place, share of the time, and where in the window |
| `source [NAME]` | the code of the selected or named definition or file |
| `lines [NAME]` | what the lines on screen connect it with |
| `popup` | the text of the popup that is open |
| `picture [FILE.png]` | save a picture of the window, by default in the cache directory. It never replaces a file of yours |
| `wait [SECONDS]` | wait until loading, runs and questions are over |

| To drive | |
|---|---|
| `open PROJECT`, `back`, `forward`, `refresh` | the project. A name is enough for all that [can be opened by name](#projects-to-open) |
| `select NAME`, `magnify-on NAME` | find something, or also bring it to the middle, large |
| `focus [NAME]` | select something and bring it to the middle. The zoom and the rotation stay as they are |
| `pan left`, `right`, `up` or `down`, `[PERCENT]`, `[N times]` | look further to that side, by a quarter of the window or as much as you say, once or so many times |
| `rotate [right]`, `left`, `up` or `down`, `[DEGREES]`, `[N times]` | turn the graph in space, like dragging, by 15 degrees or as much as you say, 360 at most. `rotate 90` turns it to the right. A number below zero, `rotate -90`, goes the other way. `turn` does the same |
| `rotate polar [up]` or `down`, `[DEGREES]`, `[N times]` | turn it over: up moves its front up, so that you see more of it from below |
| `rotate clockwise` or `counterclockwise`, `[DEGREES]`, `[N times]` | turn the picture. `C-l` or `fit` makes it upright again |
| `magnify [TIMES]`, `zoom-out [TIMES]`, `zoom`, `zoom 3 times`, `zoom PERCENT`, `fit` | the size. A number alone is a percentage after `zoom`, and how many times after the other two. `zoom-in` and `zoom-on` still work for `magnify` and `magnify-on` |
| `level packages`, `files`, `definitions`, `forms`, `less` or `more` | the [level of detail](#levels-of-detail) |
| `enter [NAME]`, `out`, `top` | go into a file or definition, and back out |
| `around [NAME]`, `wider`, `narrower`, `path NAME` | what is around a definition, or the way to another |
| `show packages`, `classes`, `conditions`, `impact`, `unused` or `everything` | the other views |
| `code`, `edit [NAME]` | show the source in a popup, or open it in Emacs |
| `close` | close the popup with an answer, code or a value |
| `profile [NAME]` | measure CPU time and memory of the test suite, and then show NAME |
| `test`, `coverage`, `check` | the same as `C-c t`, `r` and `C-c e` |
| `memory`, `hide-unused`, `stop` | with timings: the other measure, what took no time, and the end of the run |

A name can be written as it is said: `path reset` finds `path-reset`. The kind can come first, as
in `file keys`, `function run` or `parameter count`, and a place like `main.lisp:12` works too.
Where several things fit, nothing happens, and the answer lists them.

**What it can't do.** A request is looked up in this list and nothing else. None of it is ever
evaluated, and there is no command for keys, for an expression to run, for a running Lisp, for the
account of a project or for quitting. When the viewer asks something, it takes no commands until
you have answered in the window, so whether code runs under your account stays yours to say. It
asks each time that another program wants to run something, even if you have said that you trust
the project, unless the project has an account of its own.

**Who can use it.** The requests go through a Unix socket in the viewer's cache directory, in a
part that only your account can open. Any program that runs under your account could use it, but
such a program can read your files anyway. What the other program gets to see leaves your
computer if that program sends it somewhere, as Claude Code does with what it reads.

## Speaking to it

Once the [speech program](#setting-up-speech) is there, the viewer listens from the start. `C-c v`, or
saying "stop listening", turns the microphone off, also for the next time, and `C-c v` turns it on
again. The line at the bottom shows for as long as it is on.

It listens only while its window has the keyboard. When you go to another window, or minimize this one, the
microphone closes, and what you were saying is dropped. It opens again when you come back, unless you had
turned it off. A command that was understood is still carried out, and so is a request that Claude has already.
After the pause what you say is for commands, so say "Claude" again to go on with it. If several viewers run, the
one with the keyboard listens.

Say a command at any time, without a word before it. For anything else, say "Claude" first, alone or in
the same breath.

**Where it ends.** A pause ends what you say. A command that is complete, such as "magnify
main.lisp", is done as soon as it is written down. So are "magnify three times" and "rotate left ninety
degrees". One that could go on, such as "magnify", "pan right" or "rotate ninety degrees", or a name that begins
a longer one, takes a pause of about 0.7 seconds. For Claude it is 2.5 seconds, so that you
can think in between. "Over" as the last word still ends a request at once.

### The line at the bottom

![The word LISTENING, the selected function, and tips on what to say, partly out of sight](pictures/voice.png)

At the left it says what the microphone does, and that stays where it is: LISTENING for commands, HEARING
while someone speaks, WRITING down what was said, TO CLAUDE while what you say goes there, CLAUDE WORKS, or
PAUSED while another window has the keyboard. A click on it turns the microphone off.

Beside the messages, tips on what you can say move by from right to left. What is in quotes works as it
stands, with names from the project on screen. What fits the moment comes first, such as "go out" while you
are inside a file. They stand still while the mouse is over them or the microphone is paused, and leave when
there is little room.

What was heard takes the place of the tips for 4 seconds. If it did nothing, it is red, says why, and stays
for 9.

### Commands

A phrase counts only if it is all that you say between two pauses, so talk in the room rarely does
anything. The line at the bottom shows what was heard. If it begins like a command but isn't one, or if the project
has nothing with the name that you said, it says so in red.

| Say | |
|---|---|
| "pan left", "pan up twenty percent" | look further to that side, by a quarter of the window or as much as you say |
| "pan right three times", "pan left twice" | so many quarters, in one movement |
| "move right", "scroll down", "move the view to the left" | the same as panning, with all that can follow it |
| "rotate ninety degrees", "rotate left ninety degrees", "rotate 45 degrees to the left", "rotate" | turn the graph around the axis that goes up through it: to the right, unless you say left, and by 15 degrees if you say no number |
| "rotate polar ninety degrees", "rotate polar down 30 degrees", "polar rotate" | turn it over: up, unless you say down. Up moves its front up, so that you see more of it from below. It can go all the way around |
| "rotate minus ninety degrees", "rotate polar negative 45 degrees" | the opposite way. "Rotate left minus ninety degrees" goes to the right |
| "rotate three times", "rotate ninety degrees twice" | the same as saying it so often, in one movement of at most once around |
| "rotate clockwise", "rotate counterclockwise 45 degrees" | turn the picture |
| "turn right", "spin ninety degrees" | the same as "rotate", but not without a side or a number |
| "zoom" | one step of the mouse wheel, around the mouse |
| "magnify", "magnify a little more", "larger", "zoom out", "zoom out further", "smaller", "fit" | the size. "Fit" also makes the picture upright again. "Zoom in" does the same as "magnify" everywhere |
| "magnify three times", "zoom out twice", "zoom 5 times" | the same as saying it so often, in one movement. It takes whole numbers from 1, and stops where the zoom ends |
| "magnify path reset", "magnify on records dot lisp", "magnify this" | bring something, or the selection, to the middle, large. If the picture is large already, the size stays as it is |
| "focus path reset", "focus on records dot lisp", "center on helper", "focus" | select something, or take the selection, and bring it to the middle. The zoom and the rotation stay as they are. "Center" alone is the same as "fit" |
| "select ...", "find ...", "go to ...", "where is ..." | select something |
| "edit file main", "edit path reset", "edit this", "open main dot lisp" | open it in Emacs |
| "go into ...", "look inside", "go out", "top level" | go into a file or definition, and back out |
| "more detail", "less detail", "package level", "file level", "show definitions", "forms" | the [level of detail](#levels-of-detail) |
| "show packages", "show classes", "show conditions", "show impact", "show everything" | the other views |
| "show the code" | the source of the selection in a popup |
| "thanks", "thank you very much", "close it" | close the box with an answer from Claude, code or a value |
| "profile", "get me a memory and CPU profile on file reader" | measure the test suite, and show that part |
| "memory", "hide unused code", "stop profiling" | with timings. "Stop" alone counts only during a run, and "refresh" alone only without one, because it ends the run |
| "run the tests", "run test packages", "coverage" | the same as `C-c t` and `r` |
| "open project school tracker", "open library cl ppcre" | open any project that [can be opened by name](#projects-to-open) |
| "open project" | the same list as `C-x C-f`, to choose with the keyboard or the mouse |
| "back", "forward", "refresh" | the project |
| "stop listening" | turn the microphone off |
| "over" | as the last word: do it at once, without waiting for the pause |
| "Claude, what does this do?", "view command" | speak to [Claude](#claude), and back to commands |

Panning and turning take a moment, and end exactly where you said. What you say meanwhile is added to it, and
dragging with the mouse ends it.

"Pan right" is sometimes written down as "turn right", which rotates the graph. If that happens to you, say
"move right".

**Names** are said the way they read, without hyphens and stars: "path reset" is `path-reset`, and
"main" is `main.lisp`. The kind can come first: "function run", "macro with opened code", "package
outer", "parameter count". If several things have the name, or if nothing quite does but something
sounds like it, a numbered list comes up. Say the number, or "cancel". After "go to", "look in", "find"
and "where is", which are also said to others, only the whole name counts. The small word before a name can
be left out: "magnify records" is "magnify on records". Keep it for a name that begins with such a word
or means something else after "magnify": "magnify on in place", "magnify on more", "magnify on
three times".

### Claude

"Claude, what does this function do?" "Show me what calls it." "Which file takes the most time, and
why?" The viewer runs Claude Code for this, which looks at the window, drives it, and answers in a
box. It remembers what was said before, as long as the viewer runs. While it works, say "stop", or
press `C-g`, to end that. "View command" ends it too, and the next phrase is a command again. It can
also go before a command: "view command, pan left".

"Thanks" closes the box when you have read it. That is never sent to Claude, and while Claude still works
it does nothing. Neither do questions, the results of tests or the panels for settings go away with it.

Claude listens on for half a minute after the last word, and then takes commands again, so that what
you say to others isn't sent. Say "Claude" to go on.

Claude Code runs under your account and with your login, but it gets nothing except the viewer's
[fixed commands](#letting-another-program-drive): it can't run programs or read or change files on its
own, and your settings, hooks and other tools for it are left out. So code that it reads there can't
talk it into much. What you say to it is sent to Claude as text, and so are the code, names and
pictures that it asks the viewer for. The sound is not. It counts towards your Claude plan.

### What can't be said

The phrases lead to the same fixed commands that
[another program](#letting-another-program-drive) has, with the same limits. A microphone hears
everyone in the room, and a video too, so whether code may run is only answered with the keyboard
or the mouse. That question comes each time, also for a project that you trust, unless it has an
account of its own.

### Choosing the microphone

`C-c i` opens a panel with all microphones, a meter and the input volume.

![The panel with three choices, a green meter past its white line, and what was heard](pictures/microphone.png)

- **The microphone**: up and down, or a click, choose one, and the viewer listens to it at once. "What
  the system uses" follows the choice in your desktop's sound settings. If the one that you chose
  isn't plugged in when the viewer starts, it takes that one and says so.
- **The level** moves while you speak. It has to pass the white line for the viewer to notice that
  someone speaks, and turns bright green then. In silence it should stay below. The line moves up if
  the room is loud.
- **The volume**: `-` and `+`, or a click on the bar, set it from 10% to 800%. It makes what the viewer
  hears louder or quieter, and changes nothing for other programs. If the sound is already too loud
  when it arrives, a line says so. Only the sound settings of the system can help then.
- **What was heard** is below, so you can speak a test sentence. While the panel is open, nothing that
  you say does anything or goes to Claude.

`RET` or `C-g` closes the panel. Your choices are kept for the next time.

### Setting up speech

One of two programs writes down what you say. If both are missing, `C-c v` shows the commands that get
them, and copies those for one of them if you like. The viewer doesn't run them. Both put their files into
`speech/` in the viewer's data directory, and `C-c i` shows which one is in use.

- **Parakeet** is used if it is there. It needs a directory with the library
  [transcribe.cpp](https://github.com/handy-computer/transcribe.cpp), version 0.6, and a model whose name
  is like `parakeet-*.gguf`, together 800 MB. The commands get them for Linux on x86-64, and check that
  the files are the right ones. It takes about 1.2 GB of memory, also while the viewer
  pauses because another window has the keyboard, so that it can go on at once. `C-c v` gives that back.
- **Whisper** is smaller. It needs the program `whisper-cli` and one of its models. The largest one whose
  name is like `ggml-*.bin` is used, so you can try a larger one, which hears better and takes longer. If
  Parakeet stops working, Whisper goes on if it is there, and a message says so.

`CLOUD_VIEW_SPEECH` in the environment names another program in place of `whisper-cli`, which is then
used even if Parakeet is there. To go from Whisper to Parakeet, take the commands from
[here](#commands-for-parakeet), or remove the model from `speech/` and press `C-c v`.

**What it expects to hear.** Parakeet gets the words of the commands, the names of your own projects, those of
all packages, files and definitions in the open one, and those of libraries, up to 3000 names. The viewer takes them from the source once, when you open the
project. A name that is like a command but for its ending, such as `zoomed-in`, is left out, so that the
command wins. Whisper has only room for some names that are on screen.

For Claude, the viewer needs Claude Code. It takes `claude` from your `PATH` or from where its
installer puts it. It has to be signed in once, also if you are signed in to Claude's desktop app,
which keeps its sign-in to itself. If something is missing, saying "Claude" shows the command for it, and copies it if you like. `CLOUD_VIEW_CLAUDE` names another program for that.

**What happens to the sound.** The viewer listens for a noise that is clearly louder than the
background, up to the next pause, and hands that to the program, which writes down the words. The sound is sent
nowhere and is never in a file.

**How long it takes.** The program has read its model already when it waits for the next sound, which takes
memory but no time of the processor. It begins to write as soon as you are quiet, before the pause is
over, and begins again if you go on. On the computer that this was made on, Parakeet takes a quarter of a
second for a command, and a command is done 0.65 s after its last word. With Whisper that is 1.2 s.

#### Commands for Parakeet

The viewer shows these with the right directory for you. Here it is in `$speech`:

```sh
speech="${XDG_DATA_HOME:-$HOME/.local/share}/cloud-view/speech"
mkdir -p "$speech"
cd "$speech"
curl -L -o library.part https://github.com/handy-computer/transcribe.cpp/releases/download/v0.6.0/transcribe-native-0.6.0-linux-x86_64-cpu-vulkan.tar.gz
echo '6c5825c73f98f7413c66450fabb31e9c3213434f9491356aa78e09ea8964da6d  library.part' | sha256sum -c && tar -xzf library.part && rm library.part
curl -L -o model.part https://huggingface.co/handy-computer/parakeet-tdt-0.6b-v2-gguf/resolve/main/parakeet-tdt-0.6b-v2-Q8_0.gguf
echo 'f0d0e99cebb6d3b83f1f7069b82b5d3c2e39a54545b0da039cb4bafd9c4e5caa  model.part' | sha256sum -c && mv model.part parakeet-tdt-0.6b-v2-Q8_0.gguf
curl -L -o parakeet-LICENSE https://huggingface.co/handy-computer/parakeet-tdt-0.6b-v2-gguf/resolve/main/LICENSE
curl -L -o parakeet-NOTICE https://huggingface.co/handy-computer/parakeet-tdt-0.6b-v2-gguf/resolve/main/NOTICE
```
