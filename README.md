# Lantern

A Lisp Machine of your own, in a browser tab.


Lantern is a small Lisp environment in the spirit of the MIT CADR and the
Symbolics Lisp Machines. A C kernel, compiled to WebAssembly, gives it
tagged memory, a copying garbage collector, a bytecode VM and a screen.
Everything above that is written in Lisp and can be read and changed while
it runs: the compiler (which compiles itself at boot), the window system,
the Listeners, the Zmacs editor, the Inspector, the debugger with restarts,
and presentations that keep printed output connected to its objects.

The original LM-2 brochure highlights its remarkably high capacity for
the early 1980s: https://www.bitsavers.org/pdf/symbolics/brochures/LM-2.pdf.

Our own interpretation in Latern:

![Lantern: a Listener, the clock, a bouncing ball and a prime finder, each a window with its own process](docs/lantern.png)

The language is most of Common Lisp: packages, CLOS with multiple dispatch,
conditions and restarts, `loop`, `format` and the pretty printer, bignums,
ratios and floats, arrays and bit vectors, Unicode strings, pathnames and
byte streams.

## Try it

```
make            # build the browser version into build/web/
make serve      # http://localhost:8742/, with world/*.lisp served to the editor
```

Or open `build/web/lisp.html`: the whole machine in one file, which works
straight from disk or from any plain web host. A saved world comes back
when you reload the page.

Some keys to start with:

| Key/Mouse | Description |
|-----------|-------------|
| Mouse-R | the system menu: new Listeners, the editor, Peek, the demos |
| F1 | Abort: stop what the selected window is doing |
| F2 | Select: the next window |
| F4 | Help: the Listener's commands |
| `(demo)` | the clock, the bouncing ball and the prime finder |
| `(ed 'name)` | Zmacs, at the definition of `name` |

Run it directly in the browser: [https://feyerabend.github.io/lantern/lisp.html](https://feyerabend.github.io/lantern/lisp.html).



## Plexi, in colour

In the late '80s and early '90s, neural networks saw a resurgence
as logic-based AI lost steam over unmet expectations. Still, they
demanded more speed and memory than most computers could offer.

In 1989 Symbolics sold Plexi, "an extensible, graphics-based development
environment for constructing neural networks", for the 3600 and the XL400:
https://www.bitsavers.org/pdf/symbolics/brochures/Plexi_1989.pdf.
Lantern has one of its own. `build/web/plexi.html` is the same machine with
a colour screen, and it starts in the Plexi editor. In the black-and-white
machine, `(plexi)` or "Plexi neural networks" in the system menu opens the
editor, and "Colour screen" turns the colour on.

![Plexi: the brochure's network, INPUT-IMAGE, COMPETE-LAYER and OUTPUT-LAYER, learning the letters of PLEXI](docs/plexi.png)

The editor draws the network as layers of cells joined by bundles of links,
with the input at the bottom. Activations show as coloured cells, as on the
brochure's cover. Link weights show as a Hinton diagram, and the error (or a
Hopfield memory's energy) as a strip chart. A click on an input cell flips
it. A click on an attribute (transfer function, update type, learning law,
rate, noise) moves it to the next choice. There are three networks from the
period:

| Network | Description |
|---------|-------------|
| Hopfield Memory | 100 cells, each linked to all the others, store the letters P, L, E, X and I and recall them from noisy copies, one cell at a time (Hopfield, 1982). The letters overlap too much for Hebb's rule, so it uses the projection rule (Personnaz, Guyon and Dreyfus, 1986). Switch the learning law to Hebbian and press Train to watch E fail. |
| Competition | The brochure's own example: INPUT-IMAGE, COMPETE-LAYER, OUTPUT-LAYER. The competing cells learn the letters from noisy images without a teacher (Kohonen, with DeSieno's conscience, 1988), and the output layer is taught what each one should produce (counter-propagation, Hecht-Nielsen, 1987). |
| Back Propagation | The 8-3-8 encoder (Rumelhart, Hinton and Williams, 1986): three hidden cells must find a code for eight patterns. |

The networks are built in Lisp with `make-network`, `add-layer` and
`connect`, and `*plexi-network*` is the one on show. Plexi was extensible, and
so is this: `(deftransfer :name (x) ...)` adds a transfer function, and
`(deflearning-law :name (net bundle) ...)` a learning law. Both appear in the
attribute menus at once.

The colour screen keeps the 8-bit framebuffer. A colour map, `*color-map*`,
gives each of the 256 inks a colour, as the colour maps of the Lisp
Machines' colour screens did. `(color-ink r g b)` and `(ink :orange)` give a
program an ink, and each colour gets the free ink closest to its own
darkness. So a colour picture still reads on the black-and-white screen.

## Macsyma

Macsyma was the algebra system of Project MAC at MIT, and from 1982
Symbolics sold it for its Lisp Machines; Maple and Mathematica came after
it. Lantern has a small one. `build/web/macsyma.html` starts with a Macsyma
window open, and in the other editions `(macsyma)` or "Macsyma symbolic
mathematics" in the system menu opens one.

![Macsyma: derivatives, integrals, a Taylor polynomial and the roots of a quadratic, drawn in 2D](docs/macsyma.png)

Lines are typed in Macsyma's language and numbered as Macsyma numbered them,
`(c1)` for the input and `(d1)` for the result, which is drawn as a formula:
fractions stacked, powers raised, roots and integral signs drawn.

| Function | Description |
|----------|-------------|
| `diff(e, x)`, `diff(e, x, n)` | the derivative, or the n-th |
| `integrate(e, x)`, `integrate(e, x, a, b)` | the integral, or the definite integral, by a table, substitution and integration by parts, after Moses' SIN (1967); what it cannot do it leaves as an integral |
| `expand(e)`, `subst(new, old, e)`, `float(e)` | multiply out, substitute, work out as a float |
| `taylor(e, x, a, n)`, `solve(eq, x)` | the Taylor polynomial, the roots of an equation of degree 1 or 2 |
| `ratsimp(e)`, `factor(e)` | a quotient of polynomials in lowest terms; a polynomial or a number in factors |
| `limit(e, x, a)`, `limit(e, x, a, plus)` | the limit, from both sides or one, also at `inf` and `minf` |
| `plot2d(e, [x, a, b])` | a graph of `e`, drawn in the window as a result |

`%` is the last result and `d3` the result of line 3; `a : 3` gives `a` a
value and `f(x) := x^3 - x` defines a function. Numbers are exact: `1/3 +
1/6` is `1/2` and `sqrt(8)` is `2 sqrt(2)`. Every part of a result is a
presentation: Mouse-L on it puts it into the line being typed, Mouse-R
offers to differentiate, integrate, expand it or work it out as a float.
Page Up and Page Down (or m-V and c-V) scroll back through the lines.

Run Macsyma: [https://feyerabend.github.io/lantern/macsyma.html](https://feyerabend.github.io/lantern/macsyma.html).

## The Document Examiner

The Document Examiner was the reader for the Symbolics documentation, from
Genera 7 (1986). Lantern's reads Lantern's own documents: this file, the
overview, the comparison with the Lisp Machines, the products and the plan.
`build/web/docex.html` starts with it open, and `(document-examiner)` or
"Document Examiner" in the system menu opens it in the other editions.

![The Document Examiner: the Macsyma topic of this file, with its table, the candidate topics for "macsyma" and the bookmarks](docs/docex.png)

As in the original, it shows one topic at a time, with the candidate topics
and the bookmarks beside it; every topic read gets a bookmark, and Back
goes to the one before. Type a word and Return on the `Show:` line to see
the topics that mention it. Links are presentations: Mouse-L follows one,
and on a Lisp name in `code` it opens the definition in Zmacs. Mouse-R on
any symbol, in a Listener too, offers Find in Documents. Text size switches
the page to the large fonts.

Run it: [https://feyerabend.github.io/lantern/docex.html](https://feyerabend.github.io/lantern/docex.html).

## S-Paint

S-Paint was the paint program of the Symbolics Graphics Division in the mid
1980s, for the colour screens of the Symbolics machines. Lantern's is a
small one. `build/web/paint.html` starts with it on the colour screen, and
`(s-paint)` or "S-Paint" in the system menu opens it in the other editions.

![S-Paint: a house, a tree, hills, a sun and sprayed clouds, painted with its tools](docs/paint.png)

The tools are Brush, Spray and Eraser, which paint while Mouse-L is held;
Line, Rectangle, Block, Circle and Disc, dragged out; and Fill. There are
four sizes, a palette of twenty colours, Undo (twice to redo), Clear, and
Save, which downloads the picture as a `.bmp` file. A saved world keeps the
picture.

Run it: [https://feyerabend.github.io/lantern/paint.html](https://feyerabend.github.io/lantern/paint.html).

## S-Geometry

S-Geometry was S-Paint's companion: the Graphics Division's modelling
program, whose models went on to S-Render and S-Dynamics. Lantern's places
solid shapes on a ground and looks at them through a camera that turns
about them. `build/web/geometry.html` starts with a few shapes on the
colour screen, and `(s-geometry)` or "S-Geometry" in the system menu opens
it in the other editions.

![S-Geometry: a cube, a sphere, a cone, a cylinder, a torus and a pyramid, shaded, on a ground grid](docs/geometry.png)

The panel adds cubes, pyramids, cylinders, cones, spheres and tori, and
shows them as wire frames, with hidden lines taken away, or shaded by a
lamp. Mouse-L on a shape selects it, and dragged it moves it over the
ground; dragged anywhere else it turns the view. The commands make the
selected shape bigger, smaller, taller or flatter, turn or delete it, move
the camera, set the view spinning, and Save downloads the model as a
Wavefront `.obj` file.

Run it: [https://feyerabend.github.io/lantern/geometry.html](https://feyerabend.github.io/lantern/geometry.html).

## KEE

KEE, the Knowledge Engineering Environment of IntelliCorp (1983), built
expert systems on the Lisp Machines from knowledge bases of frames, which
it called units, rules over their slots, and instruments that showed the
values. `build/web/kee.html` opens a small process plant: its knowledge
base, a panel of its instruments, and a Listener. `(kee)` or "KEE knowledge
bases" in the system menu opens the browser in the other editions, and
`(plant-panel)` the instruments.

![KEE: the plant's units as a graph, PUMP.1's slots, the plant's instruments, and a Listener explaining a rule's conclusion](docs/kee.png)

A unit is a class, a member of classes, or both. A class's *member slots*
are inherited by its subclasses and become *own slots* of its members, so
PUMP.1 gets its maximum pressure from CENTRIFUGAL.PUMPS and its status
from EQUIPMENT. Slots have facets: a value class, a cardinality, an
inheritance role (the nearest values, or the union of all of them), and
`if-needed`, which computes a value when none is stored. The browser draws
the knowledge base as a graph, a solid line to a subclass and a dotted one
to a member. Mouse-L on a unit shows its slots and where each value comes
from, and the units named there can be clicked too.

```lisp
(get-value 'pump.2 'max.pressure)   ; => 40, from PISTON.PUMPS
(get-values 'cs.1 'measures)        ; => (PRESSURE TEMPERATURE), from both its classes
(put-value 'tank.a 'level 4500)     ; the browser shows it at once
```

Rules are written as KEE wrote them, and run forward over the knowledge
base, or backward from a question; each value a rule concludes keeps its
reason:

```lisp
(defrule tank-high
  "A tank more than 90 per cent full raises its alarm."
  (if (?t is in tanks) (the fullness of ?t is ?f) (> ?f 90)
   then (the alarm of ?t is high)))

(forward-chain)                         ; => what the rules concluded
(find-value 'relief.1 'position)        ; backward: the rules that conclude it
(query '(the alarm of ?t is high))      ; => the tanks whose alarm is high
(explain 'pump.1 'status)               ; the rule, and its premises at the time
```

The panel shows slots as a dial, a thermometer, lamps, a digital readout
and a strip chart, and sets them with sliders. Run (or Step) runs the
plant a minute at a time: the pump fills the tank, a rule stops it when
the tank is nearly full, another starts it again when it is nearly empty,
and the strip chart draws the level going up and down. Dragging the
pressure slider past 12 bar opens the relief valve, by rule.

Run it: [https://feyerabend.github.io/lantern/kee.html](https://feyerabend.github.io/lantern/kee.html).

## AM

AM, the Automated Mathematician (Douglas Lenat, Stanford, 1976), started
from concepts about sets and worked from an agenda of tasks, the most
worthwhile first, each with its reasons. In its best known run it found
numbers, addition, multiplication, divisors and the primes, and came upon
Goldbach's conjecture and unique factorisation. `build/web/am.html` opens
Lantern's AM at the start of that run; `(am)` or "AM, the Automated
Mathematician" in the system menu opens it in the other editions.

![AM after twenty tasks: the agenda, the concepts it has made, its two conjectures, and the log](docs/am.png)

Run or Step does the best task on the agenda. Filling in examples of EQUAL
finds it rarely true, so it is weakened to EQUAL-LENGTH; the simplest
member of each class of that is a bag of T's, which AM calls NUMBERS. The
operations on bags, restricted to numbers, are ADD, SUBTRACT and SUCCESSOR;
ADD repeated is TIMES, TIMES repeated is POWER, and TIMES inverted is
DIVISORS-OF. The numbers with just two divisors are unusual: PRIMES. With
those it notices that every even number up to 40 is the sum of two primes,
and that every number up to 40 is a product of them. Mouse-L on a concept
shows it in the KEE browser, where the concepts are units with their worth,
examples, definition and origin.

```lisp
(am-run 20)                                  ; => the concepts, BAGS to SQUARES-OF-PRIMES
(funcall (am-algorithm (am-concept 'divisors-of)) 12)   ; => (1 2 3 4 6 12)
*am-conjectures*                             ; Goldbach's, and factorisation
```

This is a small reconstruction, not AM. It has a dozen concepts and nine
heuristics where AM had about a hundred and 250, and the heuristics and
worths are written so that this run happens. That was said of AM too:
G. D. Ritchie and F. K. Hanna, *AM: A Case Study in AI Methodology*
(Artificial Intelligence 23, 1984), found its published run hard to
reproduce from its heuristics, and Lenat and J. S. Brown, *Why AM and
EURISKO Appear to Work* (Artificial Intelligence 23, 1984), credit much of
it to Lisp, in which a small change to a definition is often a meaningful
one. What Lantern's shows is the mechanism: an agenda with reasons,
heuristics that make concepts and propose tasks, and worths that choose
what comes next.

Run it: [https://feyerabend.github.io/lantern/am.html](https://feyerabend.github.io/lantern/am.html).

## The Notebook

The Notebook keeps Lisp and its results together in a document of cells, as
Mathematica's notebooks did from 1988. `build/web/notebook.html` opens an
example; `(notebook)` or "Notebook of Lisp cells" in the system menu opens
one in the other editions.

![The Notebook: a Lisp cell's value drawn as a graph, and a cell whose value is three KEE instruments on an oven's temperature: a slider, a dial and a thermometer](docs/notebook.png)

A Lisp cell is edited with Zmacs's keys, and Shift-Return (or c-Return)
evaluates its forms in the world, as the Listener would. What they print is
kept under the cell in grey, then the value of the last form; an error
stops the cell and is kept under it, rather than opening the debugger, and
Abort (F1) stops a cell that does not end. A text cell holds prose, and a
line starting `# ` is a heading. Up and Down go on from one cell into the
next; m-X gives the commands by name (New Cell, Text Cell, Evaluate All,
Open Notebook, ...).

A Macsyma cell (the Macsyma button, or m-X Macsyma Cell) holds lines of
Macsyma, each ended by `;` (or `$`, not to show the result), and its
results are drawn as formulas, numbered (c n) and (d n); `plot2d` draws a
graph. Some Lisp values are drawn too: a box, such as `(plot #'sin 0 10)`
makes, and KEE's instruments, live on their slots, so dragging a slider
puts the value and the rules run. Values are presentations, as in the
Listener: Mouse-L on a value or a part of it inspects it, and on a part of
a formula puts it into the cell being edited; Mouse-R offers the commands
for it, among them Differentiate and Integrate, which make a Macsyma cell
and evaluate it.

A notebook is saved (c-X c-S, or Save) as a `.lisp` file, with the text and
the outputs as comments, so it loads as Lisp too:

```lisp
;;;; CELL LISP 1
(defun square (x) (* x x))
;;;; OUTPUT
;; => SQUARE
```

It is kept where the editor keeps files: in the browser, in a folder you
chose, or, under `make serve`, in `notebooks/` beside `world/`.
`(notebook "squares.lisp")` opens one from Lisp. A Macsyma cell's lines
are comments in the file too, and a drawn result is kept as its text: it
is drawn again when the cell is evaluated again.

Run it: [https://feyerabend.github.io/lantern/notebook.html](https://feyerabend.github.io/lantern/notebook.html).

Plexi, Macsyma, the Document Examiner, S-Paint, S-Geometry, KEE, AM and the Notebook are Lantern's *layered products*, as Symbolics
called the programs it sold to run on Genera. A product is loaded the first
time it is used, so the machine boots without them; `(load-product
:macsyma)` loads one at once. [PRODUCTS.md](PRODUCTS.md) is the plan for
the others.

## Building

You need clang with the `wasm32` target, `wasm-ld` (from LLVM's lld), and
Python 3. No Emscripten, no libc in the kernel.

- **macOS:** `brew install llvm lld` (`wasm-ld` comes with lld). If your
  clang has no WebAssembly target, use LLVM's:
  `make CLANG=$(brew --prefix llvm)/bin/clang`.
- **Linux:** `apt install clang lld python3`.

```
make            # the browser version
make lisp       # a native REPL: ./build/lisp
make test       # the Lisp test suites (also under ASan/UBSan, a small heap and
                # GC stress), error reports, world images, and the screen tests
```

`make pdf` builds the manual from `docs/*.md`. It needs
[Tectonic](https://tectonic-typesetting.github.io) and the fonts the book
uses (Charter, Helvetica Neue, Menlo, as on macOS); the built PDF is in the
repository.

Run Plexi, in colour: [https://feyerabend.github.io/lantern/plexi.html](https://feyerabend.github.io/lantern/plexi.html).


## Reading

- [The manual](docs/A-Lisp-Machine-in-the-Browser.pdf) (PDF): the preface,
  the machine, and the history of the Lisp Machines.
- [docs/OVERVIEW.md](docs/OVERVIEW.md): what Lantern is, how it is built,
  and the language.
- [docs/LISP-MACHINES.md](docs/LISP-MACHINES.md): the original machines,
  and how each part of Lantern compares with them.
- [PLAN.md](PLAN.md): how it was built, milestone by milestone.
- [PRODUCTS.md](PRODUCTS.md): the layered products: Plexi and Macsyma, and
  the Document Examiner, S-Paint, S-Geometry, KEE, AM and the Notebook.

## The source

| Folder | Description |
|---|---|
| `kernel/` | the C kernel: memory, garbage collector, reader, printer, interpreter, VM, graphics, files |
| `world/` | the Lisp world, loaded in order at boot: compiler, objects, Common Lisp, windows and tools; the products (Plexi, Macsyma, the Document Examiner, S-Paint, S-Geometry, KEE, AM, the Notebook) are loaded when first used |
| `host/` | the browser side (`host.js`, `index.html`) and the native REPL |
| `fonts/` | the bitmap font, as text |
| `tests/` | the Lisp test suites and the screen tests |
| `tools/` | build helpers, the development file server, the screenshot tool |
| `docs/` | the manual and its sources |

## License

MIT; see [LICENSE](LICENSE).
