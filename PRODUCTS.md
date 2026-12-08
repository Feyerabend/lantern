# PRODUCTS — the layered products

Symbolics sold Genera, and on top of it a line of *layered products*:
Macsyma, Plexi, Joshua, Statice, S-Graphics, the Document Examiner and
others. Each was a program of its own, bought separately, and each ran in
the same world as everything else and used its windows, presentations and
objects.

Lantern follows the same plan. There is one machine (`kernel/`, `world/`,
`host/`) and the products are built on top of it. They stay in this
repository, so each one gets every fix to the kernel, the compiler and the
window system, and each one pushes on the part of the machine it needs most.
Plexi is the first of them (M20 in [PLAN.md](PLAN.md)). This file is the
plan for the rest.

Each product is a reconstruction in Lisp. It is not the original program.
Its file starts with a header that names the original, says when it was
sold and by whom, and gives the sources it follows, as `world/plexi.lisp`
does.

## The products

| Product | After | What Lantern's will do |
|---|---|---|
| Plexi (done) | Symbolics, 1989 | Neural networks drawn as layers of cells, learning live, in colour. |
| Macsyma (done) | MIT, then Symbolics from 1982 | Symbolic mathematics: differentiation, simplification and the integration of simple expressions, with the results drawn as 2D formulas made of presentations. |
| Document Examiner (done) | Symbolics Genera 7, 1986 | A hypertext reader for Lantern's own documentation, where every link is a presentation, with bookmarks and a history. |
| KEE (done) | IntelliCorp, 1983 | An expert system shell: a knowledge base of frames on CLOS, rules, and instruments (gauges, dials, sliders) tied to slots. |
| S-Paint (done) | Symbolics Graphics Division, mid 1980s | A paint program for the colour screen, with palettes and brushes. |
| S-Geometry (done) | Symbolics Graphics Division, mid 1980s | A small 3D wireframe modeller: objects that can be turned and moved with the mouse. |
| AM (done) | Douglas Lenat, 1976 | A discovery program that works its way from sets to numbers, divisors and primes, with its agenda of tasks shown live. |
| Notebook (done) | Mathematica, 1988 | Documents of cells in which code, results, formulas and graphics sit together; a Listener that can be edited and saved. |

## What they have in common

Most of the products need the same few things. Each of these is built once,
with the first product that needs it, and becomes part of the machine:

- **Products themselves (done, M21).** `world/products.lisp`:
  `(defproduct :macsyma :title "Macsyma" :menu "Macsyma symbolic
  mathematics" :file "macsyma.lisp" :start macsyma :edition
  macsyma-edition :autoload (macsyma-eval ...))` gives the product
  its system-menu line and makes it an edition, with a saved world of its
  own in the browser. The kernel takes the edition by name, so a new
  edition needs only its `defproduct` and its page in the Makefile.
- **Loading a product when it is used (done, M22).** The product files
  are kept in the world's source after a line `;;;; PRODUCTS`, where the
  kernel stops loading at boot. Until a product is loaded, its start and
  edition functions, and those named in `:autoload`, are stubs that load
  it and then call the real one. The world boots at 280k words instead of
  339k, and a new product adds nothing to the boot until it is opened.
- **Box layout (done, M21).** `world/boxes.lisp`: formulas (Macsyma) and
  cells (the Notebook) are nested boxes with a width, an ascent and a
  descent, and a box can carry an object, so each part of what is drawn
  stays tied to it. The Document Examiner lays out its pages with lines of
  pieces in several fonts instead, since a box has one font.
- **Instruments.** Gauges, dials, sliders and strip charts that are tied to
  a value and follow it. Built with KEE, then used in Plexi (rate and noise as
  sliders), in S-Paint (brush size) and in the Notebook. Plexi's strip chart
  is the start of it.
- **Fonts (done, M22).** Besides the 5×9 font there are large fonts,
  10×18, plain, bold and fixed: the 5×9 glyphs doubled with Scale2x, built
  the first time they are asked for (`(large-font :bold t)`). Font rasters
  are kept one bit a pixel. A font drawn for the size, rather than doubled,
  can come later if the Document Examiner needs it.

## The order

1. **Macsyma (done).** It brought in `defproduct` and box layout, and then
   loading on use (M22).
2. **Document Examiner (done, M23).** It reads the documents that describe
   the products that come after it.
3. **KEE (done, M26 and M27).** Brings in
   instruments, which then go back into Plexi.
4. **S-Paint (done, M24), then S-Geometry (done, M25).** They depend on
   little but the colour screen and can be done at any point.
5. **AM (done, M28).** Depended on nothing new but KEE, where it keeps its
   concepts. Eurisko was left out.
6. **Notebook (done, M29 and M30).** Last, because it brings together the others: Macsyma's
   formulas, plots, the Document Examiner's text and KEE's instruments.

Each product has its own test file in `tests/lisp/`, its own screen test and
picture in `docs/`, a section in the README and, where it says something
about the original machines, a part in [docs/LISP-MACHINES.md](docs/LISP-MACHINES.md).

## Macsyma (done, M21)

`world/macsyma.lisp`, `(macsyma)`, and `macsyma.html`. What was planned is
below; all of it was built, with `taylor`, `solve` (degree 1 and 2), `subst`
and `float` besides, and in M22 `ratsimp`, `factor`, `limit`, `plot2d` and
scrolling back. The reader takes Macsyma's infix language from the start,
not Lisp forms.

Lisp suits this well. Expressions are lists, and the machine already has
exact arithmetic: bignums and ratios, so `1/3 + 1/6` is `1/2`, not `0.5`.

- **Expressions.** Lisp forms to start with: `(+ (* 3 (expt x 2)) (sin x))`.
  Later a reader for Macsyma's infix language: `diff(x^2*sin(x), x);`.
- **Simplification.** A canonical form for sums and products (collect like
  terms, combine powers, fold constants, order the terms), then rules on
  top of it.
- **Differentiation.** The usual rules, through the simplifier.
- **Integration.** Linearity, polynomials, a table of standard forms, and
  integration by substitution where the derivative of the inner function is
  a factor, roughly the first stage of Moses' SIN. That covers most of the
  examples from the period.
- **Display.** Results in 2D: fractions stacked, exponents raised, roots
  drawn. Every subexpression is a presentation, so a click on a term can
  simplify it, differentiate it or open it in the Inspector.
- **Lines.** Inputs and results are numbered, `(c1)` and `(d1)`, as in
  Macsyma, and `%` and `d1` refer back to them.
- **Done when:** the Macsyma edition boots into a Macsyma Listener, the
  derivative and the integral of a set of test expressions come out right
  and simplified, and the results are drawn as 2D formulas whose parts can
  be clicked. `tests/lisp/macsyma.lisp` checks the algebra, and a screen test
  the drawing.

## Document Examiner (done, M23)

`world/docex.lisp`, `(document-examiner)`, and `docex.html`. What was
planned, and how it came out:

- The documents are `docs/*.md` with the README, PRODUCTS and PLAN. They
  are not turned into Lisp at build time, as first planned, but kept as
  Markdown in the world's source and read on the machine the first time
  the reader opens, so the reader of the documents is itself in Lisp.
- A reader window with the parts the original had: the viewer, the
  candidates, the bookmarks (every topic read, which is also the history)
  and a command line. Each link and each defined Lisp name is a
  presentation: a click on a link follows it, and a click on a function
  goes to its source in Zmacs.
- Looking up words in the titles and the text.
- The pages are laid out by their own small layout of lines and pieces,
  not by `world/boxes.lisp`, whose boxes have one font; the Notebook can
  bring the two together.

## KEE

- Frames (done, M26): units in knowledge bases, own and member slots with
  facets (value class, cardinality, inheritance role, if-needed), and
  inheritance; a browser that draws the knowledge base as a graph.
  `world/kee.lisp`, `(kee)`, `kee.html`. Units are not CLOS classes: a KEE
  class is itself a unit with slots, and can change while it has members.
- Rules (done, M27) forward and backward over the slots, with a record of
  why each value was concluded (`why`, `explain`).
- Instruments (done, M27): a dial, a thermometer, a digital readout, a
  lamp, a slider and a strip chart. Each is tied to a slot, shows its value
  as it changes, and a slider sets it.
- An example knowledge base, a process plant, with its instruments on a
  panel and a simulation the rules keep in bounds (done, M27).

## S-Paint and S-Geometry

- S-Paint (done, M24): a canvas on the colour screen, a palette from the
  colour map, brushes (brush, spray, eraser) in four sizes, lines,
  rectangles, circles, fill, undo, and pictures saved as `.bmp` files.
  `world/paint.lisp`, `(s-paint)`, `paint.html`.
- S-Geometry (done, M25): solids in 3D (cube, pyramid, cylinder, cone,
  sphere, torus), perspective, a view that turns with the mouse, wire,
  hidden-line and shaded views, shapes moved and resized, and models saved
  as `.obj` files. `world/geometry.lisp`, `(s-geometry)`, `geometry.html`.

## AM (done, M28)

- Concepts with examples, a definition, where they came from and a worth,
  kept also as units in a KEE knowledge base (done).
- Nine heuristics that make concepts and propose tasks with reasons, and an
  agenda ordered by worth (done). They are written as Lisp functions, not
  as KEE rules: AM's heuristics were procedures too.
- A run from bags to numbers, ADD, TIMES, POWER, DIVISORS-OF and the
  PRIMES, with Goldbach's conjecture and factorisation, shown in a window
  as it goes (done). `world/am.lisp`, `(am)`, `am.html`.
- The README says plainly what it is: a small reconstruction of AM's
  number-theory run, with Ritchie and Hanna's critique (done). Eurisko, whose
  heuristics are concepts too, was left out.

## Notebook

- A document of cells. An input cell is edited as in Zmacs (done, M29); its
  output is text (done, M29), a 2D formula, a plot or an instrument
  (done, M30). Text cells with headings (done, M29). Macsyma cells (done,
  M30).
- Evaluating a cell evaluates it in the world, as the Listener does, and
  the output is kept with the cell (done, M29).
- Notebooks are saved as files and opened again (done, M29): a notebook is
  a `.lisp` file, its text and outputs comments. `world/notebook.lisp`,
  `(notebook)`, `notebook.html`.
- Plots of functions, with Macsyma's expressions as the input (done, M30:
  `plot2d` in a Macsyma cell, `plot` of a Lisp function), and values as
  presentations (done, M30). The Document Examiner's text in cells was
  left out.

## Sources

- Macsyma: W. A. Martin and R. J. Fateman, *The MACSYMA System*, 1971;
  J. Moses, *Symbolic Integration*, MIT thesis, 1967; J. Moses, *Algebraic
  Simplification: A Guide for the Perplexed*, 1971.
- Document Examiner: J. H. Walker, *Document Examiner: Delivery Interface for
  Hypertext Documents*, Hypertext '87.
- KEE: R. Fikes and T. Kehler, *The Role of Frame-Based Representation in
  Reasoning*, CACM, 1985.
- AM and Eurisko: D. B. Lenat, *AM: An Artificial Intelligence Approach to
  Discovery in Mathematics as Heuristic Search*, Stanford thesis, 1976;
  D. B. Lenat, *EURISKO: A Program That Learns New Heuristics and Domain
  Concepts*, Artificial Intelligence 21, 1983; G. D. Ritchie and F. K. Hanna,
  *AM: A Case Study in AI Methodology*, Artificial Intelligence 23, 1984;
  D. B. Lenat and J. S. Brown, *Why AM and EURISKO Appear to Work*,
  Artificial Intelligence 23, 1984.
- Mathematica: S. Wolfram, *Mathematica: A System for Doing Mathematics by
  Computer*, 1988.
- Symbolics brochures and manuals, including those for S-Paint, S-Geometry
  and the Document Examiner: https://www.bitsavers.org/pdf/symbolics/
