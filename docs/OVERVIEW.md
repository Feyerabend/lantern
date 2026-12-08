# Lantern

**Lantern** is a small Lisp environment in the spirit of the MIT and
Symbolics Lisp Machines, running in a browser tab.

## The Lisp Machines, briefly

The Lisp Machines were personal workstations built to run Lisp all the way
down. The language, the operating system, the window system and the tools
were all one Lisp world that could be changed while it ran.

- **Where they came from:** the MIT AI Lab built the first ones. CONS was
  built from 1974 and was working by 1977. The CADR followed in the late
  1970s; about 25–30 were made.
- **Who sold them:** Lisp Machines Inc. (LMI, founded 1979) and Symbolics
  (1980) sold their first machines in 1981, and Texas Instruments followed in
  the mid-1980s. Perhaps 7,000 had been sold by 1988. The buyers were mostly AI laboratories, universities,
  and companies doing research and defence work.
- **When they were in use:** from the late 1970s to the early 1990s.
  - They peaked in the mid-1980s.
  - The market collapsed between about 1987 and 1990, once ordinary Unix
    workstations running Common Lisp caught up on price and speed.
  - Symbolics machines, and from about 1993 Open Genera running in software
    on the DEC Alpha, stayed in use for some years after that.

Lantern follows their ideas, not their hardware. The last chapter tells the
story in detail and compares each part of Lantern with its original.

**The name.** Lantern is a small light carried from those machines into the
browser. It avoids the names that still belong to others: Genera, Symbolics,
Lambda, Explorer.

## The machine

Lantern runs in a browser tab. A C kernel compiled to WebAssembly provides memory,
a garbage collector, a bytecode VM and a framebuffer. Everything above it is
meant to be written in Lisp and changeable while it runs.

![The debugger in a Listener, after a division by zero: the restarts, then the backtrace, whose frames and arguments are presentations. `:Frame 0` shows the failing frame's locals by name. Everything on the screen is drawn by Lisp.](screen.png)

## What you see

A window system, drawn entirely by Lisp (`world/windows.lisp`):

- **Windows** that overlap, each with its own bitmap and usually its own
  process. Click to select one (its label turns black and it gets the
  keyboard). Drag the label to move it and the corner grip to reshape it.
- **Mouse-R** opens the system menu: Create Listener, Editor, Peek, Move,
  Reshape, Bury, Refresh, Kill, Select next window, and the demos.
- **Listener windows**: read-eval-print loops, as many as you like. A form can
  span several lines; Rubout deletes, c-U clears the input. **Abort** (F1) stops the selected window's computation at any
  instruction; **Select** (F2) goes to the next window.
- **Mouse documentation line**: what the buttons do where the pointer is.
- **Who-line**: the selected process's state (`Tyi`, `Run`, …), the selected
  window, heap use, collections, uptime, processes, screen size, last key.
- **Presentations**: values the Listener prints stay connected to their
  objects, down to each element of a list. Move the mouse over one and it is
  outlined; **Mouse-L** opens it in the **Inspector**, **Mouse-R** offers its
  commands (Describe, Show Definition, Disassemble, Use as Input). In the
  Inspector every part is presented too, so you can click your way through
  the world.
- **Commands**: `:Inspect *windows*`, `:Describe 'car`, `:Show-Definition 'fact`;
  Tab completes a command name, Help (F4) lists them.
- **The debugger**: an error opens it right where it happened, with the
  failed frames still on the stack. It lists the restarts and a backtrace.
  Click a frame to see its locals, or a restart to take it. `:Retry` calls a
  frame again (with its newest definition), and `:Return form` makes it
  return a value. Abort (F1) leaves. If the error is in a window's process,
  it gets a Debugger window. If it is in the Screen Manager, a new Screen
  Manager takes over meanwhile.
- **Zmacs**, the editor (system menu "Editor", or `(ed 'name)`): the world's
  own source files, with Emacs keys. `m-.` finds any definition, and
  **`c-sh-C` compiles the one at the cursor into the running system**:
  change a window method and the windows change. In the debugger,
  `:Edit-Frame` takes you to the failing function. Under `make serve` the
  files are the real ones on disk: **`c-X c-S` saves to `world/`**, so the
  next `make` builds your change in. `m-X Compare with File` and `Revert
  Buffer` are there too. Without a server, files are saved in the browser
  (or in a folder you choose, in Chrome and Edge). `m-X Download File` and
  `m-X Upload Files`, or dropping `.lisp` files on the page, move them in
  and out.
- **One file:** `build/web/lisp.html` is the whole machine in a single file,
  about 1 MB. Open it from disk or put it on any web host: no server is
  needed. The editions are also on the web, on GitHub Pages:
  [lisp.html](https://feyerabend.github.io/lantern/lisp.html),
  [plexi.html](https://feyerabend.github.io/lantern/plexi.html),
  [macsyma.html](https://feyerabend.github.io/lantern/macsyma.html),
  [docex.html](https://feyerabend.github.io/lantern/docex.html),
  [paint.html](https://feyerabend.github.io/lantern/paint.html),
  [geometry.html](https://feyerabend.github.io/lantern/geometry.html),
  [kee.html](https://feyerabend.github.io/lantern/kee.html),
  [am.html](https://feyerabend.github.io/lantern/am.html) and
  [notebook.html](https://feyerabend.github.io/lantern/notebook.html).
- **Peek** (system menu): the processes with what they wait for and how much
  of the machine each uses, the windows, and memory, refreshed every second.
  Mouse-R on a process or window offers Kill Process, Select Window and so on.
- `(demo)` opens a clock, a bouncing ball and a prime finder, each driven by
  its own process; `(graphics-demo)` a window of lines, circles, grey levels
  and fonts.
- **Colour:** "Colour screen" in the system menu, or `(set-color-scheme
  :color)`, shows the screen through a colour map. **Plexi** (system menu,
  or `(plexi)`) is a neural network editor, **Macsyma** (system menu,
  or `(macsyma)`) does symbolic mathematics, and the **Document Examiner**
  (system menu, or `(document-examiner)`) reads these documents on the
  machine, **S-Paint** (system menu, or `(s-paint)`) paints on the
  colour screen, **S-Geometry** (system menu, or `(s-geometry)`) models
  shapes in three dimensions, **KEE** (system menu, or `(kee)`) keeps
  knowledge bases of frames, **AM** (system menu, or `(am)`) discovers
  a little number theory, and the **Notebook** (system menu, or
  `(notebook)`) keeps Lisp and its results in cells; see below.

**The world is saved.** About 1.5 s after each command, the whole Lisp
world (every function, variable and object, the Listener's text, and every
running process) is written to the browser's storage as an image. Reloading the page brings it back in a
fraction of a millisecond. `(disk-save)` saves at once, `(forget-world)` makes
the next start fresh, Cmd+S downloads the world as a file, and dropping a
`.world` file on the page loads it. On the Lisp Machines this was a *band*.

The screen fills the browser window. Each pixel of the machine is drawn as an
exact block of 2×2 or 3×3 screen pixels, never smoothed. A panel in the bottom
right corner, shown when the mouse comes near it and for a few seconds at the
start, sets how large the pixels are (1× to 4× pixels of the page: 1× gives the
most screen, 2× is the default) and turns full screen on and off; Cmd + and
Cmd − do the same a step at a time, and Cmd 0 restores the default. The screen
is at least 480 × 360, so in a window too small for that at the size chosen,
the pixels are made smaller until it fits, and larger again when the window
grows: the panel outlines the size chosen and shows the one used.

## Plexi, in colour

In 1989 Symbolics sold Plexi for the 3600 and the XL400, "an extensible,
graphics-based development environment for constructing neural networks".
Lantern has one of its own, written in Lisp in `world/plexi.lisp`. The
page `plexi.html` is the same machine as `lisp.html` with a colour screen:
it starts in the Plexi editor and keeps a saved world of its own.

![Plexi: the brochure's own network, INPUT-IMAGE, COMPETE-LAYER and OUTPUT-LAYER, learning the letters of PLEXI. A noisy I comes in and a clean one goes out; the Hinton diagram shows what each competing cell has learned, and the strip chart the error falling.](plexi.png)

A network is layers of cells joined by bundles of links. Each layer has a
transfer function, an update type (all at once, one cell at a time in no
order, or competitive) and an end condition; each bundle has a
connectivity pattern and a learning law. The editor draws the layers as
grids of cells, with the input at the bottom, and shows the network
working: the activations as coloured cells, as on the brochure's cover, the
links into the selected layer as a Hinton diagram (a square for each link,
its area the size of the weight), and the error, or a memory's energy, as a
strip chart. A click on an input cell flips it; a click on an attribute
moves it to the next choice.

| Network | What it does |
|---|---|
| Hopfield Memory | 100 cells, each linked to all the others, store the letters P, L, E, X and I and recall them from noisy copies, one cell at a time (Hopfield, 1982). The letters overlap too much for Hebb's rule, so the links come from the projection rule (Personnaz, Guyon and Dreyfus, 1986); switch the learning law to Hebbian and E is lost. |
| Competition | The brochure's example: INPUT-IMAGE, COMPETE-LAYER, OUTPUT-LAYER. The competing cells learn the letters from noisy images, untaught (Kohonen, with DeSieno's conscience, 1988), and the output layer is taught what each should produce (counter-propagation, Hecht-Nielsen, 1987). |
| Back Propagation | The 8-3-8 encoder (Rumelhart, Hinton and Williams, 1986): three hidden cells must find a code for eight patterns. |

Networks are built in Lisp with `make-network`, `add-layer` and `connect`,
and `*plexi-network*` is the one on show. As in the original, the
paradigms can be extended: `(deftransfer :name (x) ...)` adds a transfer
function and `(deflearning-law :name (net bundle) ...)` a learning law, and
both are in the attribute menus at once.

**The colour screen.** The framebuffer is still 8 bits of ink per pixel.
`*color-map*`, 768 bytes, gives each of the 256 inks a red, green and blue,
and the kernel reads it whenever it shows the screen; without it, ink is
darkness. A program asks for `(color-ink r g b)` or `(ink :orange)`, and
each colour takes the free ink nearest its own darkness, so a colour picture
still reads on the black-and-white screen. The multiples of 17 stay the
sixteen greys.

## Macsyma

Macsyma began at Project MAC at MIT in 1968, and from 1982 Symbolics sold
it for its Lisp Machines. Lantern has a small one, in `world/macsyma.lisp`;
`macsyma.html` starts with its window open, and `(macsyma)` opens one in
the other editions.

![Macsyma: a derivative and its integral, an integral by parts, a quotient with roots, a definite integral, a Taylor polynomial, an integral it cannot do, and the roots of a quadratic, each drawn in 2D.](macsyma.png)

Lines are typed in Macsyma's language: `diff(x^2*sin(x), x);`, then
`integrate(%, x);`. The input is `(c1)` and the result `(d1)`, drawn as a
formula: fractions stacked, powers raised, roots and integral signs drawn.
`%` is the last result, `d1` a line's result by number, `a : 3` gives a
variable a value and `f(x) := x^3 - x` defines a function. The functions
are `diff`, `integrate` (indefinite and definite), `expand`, `subst`,
`taylor`, `solve` (degree 1 and 2), `float`, `ratsimp` (a quotient of
polynomials in lowest terms), `factor` (polynomials with rational roots and
integers), `limit` (two-sided or from one side, also at `inf` and `minf`)
and `plot2d(e, [x, a, b])`, which draws a graph as the result, and sin, cos, tan, log, exp,
sqrt, atan, asin, acos, sinh, cosh, tanh, abs and `n!` with `%pi`, `%e` and
`%i`.

Expressions are Lisp lists kept simplified: sums and products flat, their
numbers gathered, like terms and factors collected, sorted, so that equal
expressions are `equal`. Numbers are exact: `1/3 + 1/6` is `1/2` and
`sqrt(8)` is `2 sqrt(2)`. Integration follows the first stage of Moses'
SIN (1967): a sum term by term, constant factors out, a table of standard
forms of a linear argument, and "derivative divides" substitution; then
expansion, and integration by parts. An integral it cannot do it leaves as
an integral, as Macsyma did.

The formulas are built from boxes (`world/boxes.lisp`), and every part of
one is a presentation: Mouse-L on `x^3` in a result puts `x^3` into the
line being typed, and Mouse-R offers Differentiate, Integrate, Expand and
Float. From Lisp, `(macsyma-eval "integrate(x*sin(x^2), x)")` gives the
expression and `macsyma-string` prints one. Page Up and Page Down, or m-V
and c-V, scroll back through the lines.

Macsyma, like Plexi, is a *layered product* (`world/products.lisp`): its
source is in the world, but it is compiled the first time it is used, by
`(macsyma)`, the system menu, or any of its functions, so the machine boots
without it. `(load-product :macsyma)` loads it at once, and a saved world
keeps it.

## The Document Examiner

The Document Examiner was Genera's reader for the Symbolics documentation
(Genera 7, 1986; J. H. Walker, *Document Examiner*, Hypertext '87).
Lantern's, in `world/docex.lisp`, reads Lantern's own Markdown documents:
the README, the preface, this overview, LISP-MACHINES, PRODUCTS and the
plan. The Makefile puts them in the world's source after the products, so
the single-file pages have them too, and they are read and split into
topics, at their headings of level 1 and 2, the first time the reader is
opened. `docex.html` starts with it open.

![The Document Examiner: the Macsyma topic of the README, with its table, the candidates for "macsyma" and the bookmarks.](docex.png)

The window is laid out as the original's: the viewer, showing one topic;
the candidates, which are the documents and the topics of the one being
read, or the topics found for a word; the bookmarks, one for every topic
read, newest first; and the `Show:` line, where a word and Return look the
topics up (all the words, titles first). Back goes to the topic read
before, and Text size switches the page between the 5×9 font and the
large fonts.

The page is laid out from the Markdown in Lisp: headings, paragraphs,
lists, code, quotes and tables, whose columns share the width. Links,
topics and buttons are presentations: Mouse-L on a link follows it (to a
topic, an anchor in one, or a world file in Zmacs), and on a Lisp name in
`code` edits its definition. Find in Documents, on Mouse-R, looks up any
symbol, in a Listener as well.

## S-Paint

S-Paint was the paint program of the Symbolics Graphics Division (mid
1980s), one of its S-Products with S-Geometry, S-Render and S-Dynamics.
Lantern's, in `world/paint.lisp`, paints on a canvas of inks, like the
screen, so a picture painted in colour reads in black and white too.
`paint.html` starts with it on the colour screen.

![S-Paint: a landscape painted with its tools.](paint.png)

The panel on the left has the tools (Brush, Spray, Eraser; Line,
Rectangle, Block, Circle, Disc; Fill), four sizes, a palette of twenty
colours from the colour map, and Undo, Clear and Save. Save downloads the
picture as a 24-bit `.bmp`, in the colours shown. A shape is drawn over the
canvas while it is dragged and put on it when the button is let go; Fill
fills a row at a time. The window system gained what this needed: a window
whose `window-click` answers `:track` is told where the mouse goes
(`window-track`) until the button is let go (`window-release`).

## S-Geometry

S-Geometry, also from the Graphics Division, built the 3D models that
S-Render rendered and S-Dynamics animated. Lantern's, in
`world/geometry.lisp`, keeps a few solid shapes on a ground and draws them
through a camera that turns about the middle of it, in perspective.

![S-Geometry: six shapes, shaded.](geometry.png)

A shape is a mesh of faces, each going round anticlockwise seen from
outside, so a face turned away from the camera can be left out. The faces
that remain are drawn far ones first (the painter's algorithm), so a nearer
face covers a farther one: filled with paper and outlined in the Hidden
view, or in one of ten shades of the shape's colour in the Shaded view, by
how squarely the face looks at a lamp above and to the left of the camera.
The Wire view draws every edge. Rows of a face are filled by a kernel
primitive, `%fill-polygon`, which brought a frame from 37 ms to 9 ms.
Mouse-L picks the face drawn last under the mouse; dragging a shape moves
it over the ground, dragging anything else turns the camera. Save writes
the model as a Wavefront `.obj` file.

## KEE

KEE (IntelliCorp, 1983) was a tool for building expert systems: knowledge
bases of frames, called units, with rules over their slots and pictures of
their values. Lantern's, in `world/kee.lisp`, has all three: the frames,
the rules, and instruments tied to slots.

![KEE: a knowledge base as a graph, a unit's slots, the plant's instruments, a Listener.](kee.png)

The terms are KEE's. A unit can be a class, a member of classes, or both,
and has *own slots*, which describe it, and, as a class, *member slots*,
which describe its members: a member slot is a member slot of every
subclass and an own slot of every member, with the class's values unless a
nearer class or the member has its own. Each slot has facets: the value
class its values must belong to (a type, `(:one-of ...)`, or
`(:member-of class)`), the cardinality, the inheritance role (`:override`,
the nearest values; `:union`, all of them), and `if-needed`, a function
that computes a value when none is stored. Units are plain objects rather
than CLOS classes, because a KEE class is itself a unit with slots of its
own and can be changed while its members exist.

`get-value`, `get-values`, `put-value`, `put-values` and `remove-values`
read and change slots; `create-kb`, `create-unit`, `add-own-slot` and
`add-member-slot` build a knowledge base. The browser draws it as a graph
(a solid line to a subclass, a dotted one to a member; drag it to move it),
shows a unit's slots below with where each value comes from, and redraws
when anything changes. The example is a small process plant of pumps,
tanks, valves and sensors.

A rule is `(if premise ... then conclusion ...)`. A premise is `(the SLOT
of UNIT is VALUE)`, `(UNIT is in CLASS)`, or a Lisp form; `?name`
variables match units and values, the same one wherever they appear. A
conclusion `(the SLOT of UNIT is VALUE)` stores the value with the rule and
the variables as its reason. `forward-chain` tries every rule on every way
its premises can be matched, again until nothing new is concluded.
`find-value` chains backward: it tries the rules that conclude the slot,
proving their premises the same way (a slot already being proved is taken
as it is, so a rule that needs itself does not loop). `query` asks a
premise backward, and `why` and `explain` give the rule and its premises as
they were when it fired. Nothing is retracted when a premise stops being
true, as in KEE's rule system without its truth maintenance: the plant has
a rule for each way back.

The instruments, after KEE's ActiveImages, are a dial, a thermometer, a
digital readout, a lamp, a slider and a strip chart, each tied to a slot of
a unit and laid out on a panel window that redraws when the knowledge base
changes. A slider puts the value it is dragged to and runs the rules
forward. The plant's panel has Run and Step, which simulate it a minute at
a time (`kee-plant-step`) and then run the rules: the tank fills, STOP-FILLING
stops the pump at 90 per cent, START-FILLING starts it at 10, and the strip
chart draws the saw.

## AM

AM (Douglas Lenat, 1976) discovered mathematics by heuristic search. Its
concepts were frames with examples, a definition and a worth; its
heuristics proposed new concepts and new tasks, each with reasons; and an
agenda, ordered by worth, chose what to do next. Lantern's, in
`world/am.lisp`, is a small reconstruction of its number-theory run.

![AM: the agenda, the concepts, two conjectures, the log.](am.png)

It starts with BAGS, EQUAL, BAG-UNION, BAG-DIFFERENCE and BAG-INSERT, and
nine heuristics: fill in examples; weaken a predicate that is rarely true
(EQUAL to EQUAL-LENGTH); take canonical forms of an equivalence (bags of
T's, the NUMBERS); restrict an operation on bags to numbers (ADD, SUBTRACT,
SUCCESSOR); repeat an operation from its identity (TIMES, POWER); invert
one (DIVISORS-OF); look at the arguments whose values are unusually small
(PRIMES, SQUARES-OF-PRIMES); and look for conjectures about a type of
numbers (Goldbach's, and that every number is a product of primes). A task
proposed again keeps the higher worth and gathers reasons; a task done is
not proposed again. The run is the same each time: AM's random numbers
start from the same seed at each Restart. After twenty tasks it has made
the primes and both conjectures.

Each concept is also a unit in a KEE knowledge base named AM, types under
the types they specialise and operations and predicates as members of
OPERATIONS and PREDICATES, so Mouse-L on a concept opens it in the KEE
browser. The README says, and the source says, what this is: AM's
heuristics were many and general, these are few and chosen for this run,
which is close to what Ritchie and Hanna (1984) found of AM itself.

## The Notebook

The Notebook (`world/notebook.lisp`) is after Mathematica's notebooks
(1988): a document of cells, each a piece of Lisp with its result kept
under it, or text.

![The Notebook: a graph from PLOT, and KEE's instruments on a slot.](notebook.png)

The window shares Zmacs's editing: `world/editor.lisp` keeps what editing
needs in an `editing-mixin`, and the cell being edited is the buffer, so
every Zmacs key works in a cell (cells' buffers are not in Zmacs's list).
`redisplay` is generic, and the Notebook draws the whole document its own
way: a text cell laid out in the proportional font, with headings in the
large bold one, unless it is being edited; a Lisp cell's lines in the fixed
font, numbered In n when evaluated, then what it printed in grey and its
value as Out n, or the error with a red bar. A bracket on the right marks
each cell, thick and coloured for the one being edited.

`evaluate-cell` reads the cell's forms one by one and evaluates them with
`*standard-output*` going to a stream that keeps the text; the values of the
last form are printed with `prin1` and set `*`, `**` and `/` as the Listener
does. An error is caught and kept under the cell; Abort (F1) throws past
the evaluation, which an `unwind-protect` notes as "Aborted". Output is cut
at 200 lines.

A Macsyma cell's text is cut into statements at `;` and `$`, each given
to `macsyma-eval`; the results of those ended by `;` are kept, and drawn
as Macsyma draws them, with `mbox` (`world/boxes.lisp`). Some Lisp values
are drawn as well: a box, a Macsyma expression, a KEE instrument or a list
of them. Such an output is an `nb-graphic`; a formula's box is made the
first time the window lays the cell out, with `*mbox-window*` bound to it,
so that its parts are presentations in the Notebook and Macsyma's commands
on them (Use in Macsyma, Differentiate, ...) send their `:insert` and
`:eval` to it: the text goes into the cell being edited, and a line to
evaluate becomes a new Macsyma cell. `plot` and Macsyma's `plot2d` share
`graph-box`, in `world/boxes.lisp`.

Other values are printed as the Listener presents them, and the places of
the value and each of its parts in the text are kept with the cell, so
the window can say which part is under the mouse. `window-presentation-at`
and `presentation-rects` give the innermost one, and every row of one cut
over several. Instruments are drawn with KEE's `draw-instrument`; a
slider is tracked with `window-click`'s `:track`, puts the value and runs
the rules as on a panel, and the window redraws when `*kee-changes*`
moves, whoever changed the knowledge base.

A notebook's file is Lisp: `;;;; CELL LISP n`, `;;;; CELL MACSYMA n` and
`;;;; CELL TEXT` start the cells, `;;;; OUTPUT` the output, and text,
Macsyma and output lines are comments (`;; => ` a value, drawn ones as
their text, `;; >> ` an error). The first line says `Notebook: t`,
which is how the Notebook knows its own files and how the development
server knows to write a new one to `notebooks/` rather than refuse it: the
server writes only the world's existing files in `world/`. A notebook may
not be named after one of the world's files.

## Keyboard

| Lisp Machine key | Here |
|---|---|
| Control | Ctrl |
| Meta | Alt / Option |
| Super | Cmd |
| Hyper | not mapped yet |
| Abort / Select / Resume / Help | F1 / F2 / F3 / F4 (Abort: the selected window; Select: next window) |
| Altmode | Esc |
| Rubout | Backspace |

## Architecture

| Layer | What it is | Where |
|---|---|---|
| Hardware | the browser's WebAssembly engine, or native for tests | — |
| "Microcode" | C kernel, about 8,300 lines, no libc | `kernel/` |
| Memory | 64-bit tagged words, heap *indices*, Cheney copying GC | `mem.c`, `obj.c` |
| Text | Unicode characters, narrow and wide strings, UTF-8, case | `text.c` |
| Interpreter | explicit-stack machine: never recurses in C, can be suspended | `eval.c` |
| VM | stack bytecode, about 50 opcodes, catch/unwind records, special bindings | `vm.c` |
| "Macrocode" | bytecode produced by the Lisp compiler | — |
| Compiler | written in Lisp: macro expansion, code generation, assembly | `world/compiler.lisp` |
| Prelude | macros and list functions | `world/boot.lisp` |
| Worlds | images of the heap: save, check, load | `image.c` |
| Graphics microcode | `bitblt`, rectangles, characters from a font raster packed one bit a pixel | `gprims.c` |
| Screen, input | framebuffer and its colour map, event queue, mouse cursor | `kernel.c`, `fb.c` |
| Streams | host, Listener and string streams; all printing | `world/streams.lisp` |
| Printer | `print-object`, `*print-circle*`, the pretty printer | `world/printer.lisp`, `world/pretty.lisp` |
| Graphics | bitmaps, lines, circles, fonts built from glyph data, and large fonts (10×18) doubled from them | `world/graphics.lisp` |
| Objects | classes, mixins, generic functions, method combination | `world/objects.lisp` |
| Processes | lightweight processes, locks; scheduled by the kernel | `world/processes.lisp`, `kernel.c` |
| Window system | windows, mixins, compositing, mouse, menus, who-line | `world/windows.lisp` |
| Listener | Listener windows, each with its own process | `world/listener.lisp` |
| Presentations | presented output, commands, the Inspector | `world/presentations.lisp` |
| Demo | clock, ball, primes and graphics windows | `world/demo.lisp` |
| Colour | colour inks, ramps, the colour map, colour schemes | `world/color.lisp` |
| Products | `defproduct`: system-menu lines and editions | `world/products.lisp` |
| Plexi | networks, learning laws, the network editor | `world/plexi.lisp` |
| Boxes | 2D layout: fractions, powers, roots, integral signs | `world/boxes.lisp` |
| Macsyma | its language, simplifier, calculus, the 2D window | `world/macsyma.lisp` |
| Document Examiner | Markdown read into topics, pages laid out, lookup, links | `world/docex.lisp` |
| S-Paint | canvas, brushes, shapes, fill, palette, .bmp | `world/paint.lisp` |
| S-Geometry | meshes, camera, painter's algorithm, shading, .obj | `world/geometry.lisp` |
| KEE | units, slots, facets, inheritance, rules, instruments, the browser | `world/kee.lisp` |
| AM | concepts, the agenda, nine heuristics, the run window | `world/am.lisp` |
| Notebook | Lisp, Macsyma and text cells edited as in Zmacs, evaluated, formulas, graphs and instruments drawn, saved as Lisp | `world/notebook.lisp` |
| Host | canvas, keyboard and mouse, zoom and the screen panel, the edition | `host/host.js` |

**Boot.** The interpreter runs `boot.lisp` and `compiler.lisp`. The compiler
then compiles everything defined so far, itself included (112 functions), and
becomes the evaluator: from then on every form typed, and every `eval`, is
compiled first. With building the fonts, all of this takes about 60 ms.

**Suspendable by design.** Machine state is a handful of registers plus one
Lisp stack. The browser runs a budget of 800,000 evaluator steps per frame,
about 5 ms, so the page stays live during long computations, and F1 aborts
anywhere.

## The language

A Lisp-2 in the MacLisp / Lisp Machine Lisp tradition, with Common Lisp names:

- `defun`, `defmacro`, `lambda` with `&optional` (any default expression) and `&rest`
- lexical closures; special variables with `defvar` (shallow binding)
- `if` with an implicit-`progn` else, as in Lisp Machine Lisp; `cond`,
  `and`, `or`, `case`, `when`, `unless`
- `let`, `let*`, `setq`, `setf` on common places, `push`, `pop`, `incf`
- `while`, `dolist`, `dotimes`, the extended `loop` (for/in/from/across/being,
  collect/sum/count/maximize, when/unless, finally ...), `block`/`return-from`/`return`
- `catch`/`throw`, `unwind-protect`
- conditions: `error`, `handler-case`, `handler-bind`, `ignore-errors`;
  restarts: `restart-case`, `invoke-restart`, `cerror`
- multiple values: `values`, `multiple-value-bind`, `multiple-value-list`, `nth-value`;
  `floor`, `ceiling`, `truncate`, `round` return quotient and remainder
- `&key` arguments
- objects: `defclass` with mixins, `make-instance`, `defgeneric`, `defmethod`
  with `:before`, `:after`, `:around` and `call-next-method`; methods on
  several arguments and on `(eql value)`, unbound slots, class slots,
  `change-class`, redefining a class while instances of it exist,
  `with-slots`, `initialize-instance` methods
- processes: `process-run-function`, `process-wait`, `process-sleep`,
  `with-lock`
- presentations and commands: `present`, `inspect`, `define-command`
- backquote, `disassemble`, `compile`, `eval`, property lists, `gensym`
- integers of any size (fixnums up to 61 bits, bignums beyond, up to
  262,144 bits), strings, characters, vectors
- Unicode characters and strings: `#\é`, `#\U+03BB`, `"Grüße, κόσμε"`,
  case in Latin, Greek and Cyrillic, symbols such as `straße` and `λ`;
  UTF-8 in files and at the terminal; the font has Latin-1, Latin
  Extended-A, Greek, Cyrillic, symbols and box drawing
- hash tables (`eq`, `eql`, `equal`), `defstruct`, `format` (`~A ~S ~D ~:D ~X
  ~% ~& ~T ~{~} ~[~] ~(~)` ...), sequence functions with `:test` and `:key`
  (`sort`, `find`, `position`, `remove-duplicates`, `reduce`, `search` ...),
  string functions (`string-upcase`, `string<`, `parse-integer` ...)
- floats (IEEE doubles): `1.5`, `1e10`, `sqrt`, `exp`, `log`, `sin` ...,
  `~F`/`~E`/`~$` in `format`; mixed arithmetic gives a float
- local functions: `flet`, `labels`, `macrolet`
- packages: `defpackage`, `in-package`, `export`, `import`, `use-package`,
  `find-symbol`, `pkg:name` and `pkg::name`; the Listener starts in CL-USER
- `declare` and `the` are accepted (and ignored)
- `do`, `destructuring-bind` (also as `defmacro` lambda lists), supplied-p
  parameters, `setf` on several places and on places of one's own
  (`defsetf`, `(defun (setf f) ...)`)
- arrays of any rank, fill pointers, `vector-push-extend`, `adjust-array`,
  `coerce`, `#2A((1 2) (3 4))`
- condition classes: `define-condition`, `make-condition`, `handler-bind`,
  `signal`, `warn`, the standard types (the kernel's own errors are
  `type-error`, `division-by-zero` ...)
- input: `read`, `read-line`, `read-char` from string streams and from the
  Listener's keyboard; `load`; `#+` and `#-`
- `tagbody`/`go`, `prog`; `print-object`, structures printed as `#S(...)`,
  `*print-base*`, `*print-length*` and the rest, `write`; `format`'s
  `~<...~>`, `~W`, `~/fn/`; `logand`, `ash`, `ldb`, `dpb` ... on integers of
  any size
- symbols with escapes (`|Hello World|`); `#S(...)`, `#1=`/`#1#` and `#.`
  in the reader; `*print-circle*`; a pretty printer with logical blocks
  (`pprint`, `pprint-logical-block`, `format`'s `~<...~:>` and `~_`) that
  lays code out the way it is written
- `symbol-macrolet`, `eval-when`, `progv`, `load-time-value`,
  `define-modify-macro`; `member`, `assoc` and the set functions with
  `:test` and `:key`; doc strings and `documentation`; `trace`, `time`,
  `apropos`; `get-universal-time` and `decode-universal-time`
- ratios (`(/ 7 2)` is `7/2`), bit vectors (`#*1011`, `bit-and` ...),
  pathnames (`#P"name.type"`, `merge-pathnames`, `directory`) and byte
  streams (`read-byte`, `write-byte`)
- Lisp Machine Lisp ways kept: `member`, `assoc` and `remove` compare with
  `equal` unless given a test

```
(defun fact (n) (if (< n 2) 1 (* n (fact (1- n)))))
(fact 15)                       => 1307674368000
(fact 30)                       => 265252859812191058636308480000000
(disassemble 'fact)
  0   LREF 0
  2   FIX 2
  4   LT
  5   JMPNIL -> 11
  8   FIX 1
  10  RET
  11  GFUNC 0  ; *
  14  LREF 0
  16  GFUNC 1  ; FACT
  19  LREF 0
  21  SUB1
  22  CALL 1
  24  TAILCALL 2
```

## Numbers

| | |
|---|---|
| Boot from source, including the self-compile and fonts | about 60 ms |
| Boot from a saved world | about 1 ms; a world is about 200 KB |
| Evaluator speed | about 160 million steps/s in wasm |
| Compiled vs. interpreted | about 3× faster (fib 3.6×, tak 5×, list work 2.7×) |
| Tests | 1,364 Lisp checks, plus error, world-image, screen and rebuilt-world tests |
| Stress | 133,000+ verified garbage collections without a fault |
| Kernel size | about 710 KB of WebAssembly with the world's source inside, about 8,300 lines of C |

## Status and road map

| Milestone | State |
|---|---|
| M0 Skeleton: screen, mouse, keyboard in the browser | done |
| M1 Tiny Lisp: tagged memory, GC, reader, printer, evaluator | done |
| M2 Bytecode VM and a compiler written in Lisp | done |
| M3 Saving and loading world images | done |
| M4 Graphics and text drawn by Lisp | done |
| M5 Object system and processes | done |
| M6 Window system | done |
| M7 Presentations | done |
| M8 Debugger with restarts, the Zmacs editor, Peek (the Inspector came with M7) | done |
| M9 Files: Zmacs reads and saves `world/*.lisp` under `make serve` | done |
| M10 Self-contained: `lisp.html`, files in the browser, upload and download | done |
| M11 Common Lisp, part 1: bignums, multiple values, hash tables, `defstruct`, `format`, `loop`, sequences | done |
| M12 Common Lisp, part 2: floats, `flet`/`labels`/`macrolet`, packages | done |
| M13 Common Lisp, part 3: `do`, `destructuring-bind`, arrays, condition classes, input streams and `read`, `#+`/`#-` | done |
| M14 Common Lisp, part 4: `tagbody`/`go`, `print-object` and `#S(...)`, `format ~<~>`, bit operations on bignums | done |
| M15 Characters beyond ASCII: Unicode strings, UTF-8, case, the keyboard, a font with 583 glyphs | done |
| M16 Common Lisp, part 5: symbols with escapes, `#S` reading, `#n=`/`#n#`, `*print-circle*`, a pretty printer | done |
| M17 Common Lisp, part 6: multiple dispatch, unbound slots, `change-class`, `symbol-macrolet`, `trace` and `time`, the clock | done |
| M18 Numbers and data: ratios, bit vectors, pathnames, byte streams | done |
| M19 Release: Lantern 1.0, a clean public repository, README, MIT license, CI | done |
| M20 Colour, and Plexi: a colour map, a neural network editor, `plexi.html`, GitHub Pages | done |
| M21 Layered products, and Macsyma: `defproduct`, box layout, symbolic mathematics in 2D, `macsyma.html` | done |
| M22 Products loaded on use; Macsyma's `ratsimp`, `factor`, `limit`, `plot2d` and scrolling; large fonts, and font rasters in bits | done |
| M23 The Document Examiner: Lantern's documents read on the machine, `docex.html` | done |
| M24 S-Paint: painting on the colour screen, `paint.html` | done |
| M25 S-Geometry: shapes in 3D, wire, hidden and shaded, `geometry.html` | done |
| M26 KEE, part 1: units, slots and inheritance, the graph browser, `kee.html` | done |
| M27 KEE, part 2: rules forward and backward, instruments on slots | done |
| M28 AM: an agenda of tasks, from bags to the primes, `am.html` | done |
| M29 The Notebook, part 1: cells, evaluation, notebooks saved as Lisp, `notebook.html` | done |
| M30 The Notebook, part 2: Macsyma cells, formulas, plots and instruments as output, values as presentations | done |

## Building and running

```
make            # build the browser version into build/web/
make serve      # http://localhost:8742/, and world/*.lisp to the editor
open build/web/lisp.html   # the whole machine in one file, no server
open build/web/plexi.html  # the same, in colour, with Plexi open
open build/web/macsyma.html  # the same, with Macsyma open
make lisp       # native REPL: ./build/lisp  (--world FILE to keep a world)
make test       # all tests
make pdf        # this document
```
