# Measuring parity with Tailwind

`tw` aims to style every page exactly as Tailwind CSS v4.3.3 would. This page
says what "exactly" means, how it is checked, and what to do when a check
fails. It is written for contributors. Users only need `tw --diff`, described
in the [README](../README.md).

## What counts as the same

Comparing the two stylesheets byte for byte is too strict. `tw` prints CSS
through [cascade](https://github.com/samoht/cascade), which spells colours,
numbers and selectors differently from Tailwind, and most of those differences
change nothing on the page. Comparing them by eye is too loose. So parity has
two parts:

- **The page renders the same.** Load one HTML document under Tailwind's sheet
  and under `tw`'s, at every viewport width and interaction state (hover,
  focus, and so on) the sheets mention, and the screenshots must match pixel
  for pixel. The browser is the judge. If two spellings paint the same pixels,
  they are the same, whatever `getComputedStyle` reports.
- **The output is no larger.** `tw --minify` must never produce a bigger file
  than `tailwindcss --minify`.

The per-class renders, the examples and the site comparison below take
Tailwind's compiled sheet before lightningcss minifies it, so a difference
there is `tw` against Tailwind. `tw --diff` always minifies both sides, so it
also compares cascade's minifier with lightningcss. Chromium ignores a
declaration it cannot parse, so if Tailwind emits one and `tw` emits nothing,
the two are at parity.

A render only sees what it paints. Properties such as `cursor` or a
transition's timing leave no pixels, so for those the CSS-level comparison
below is what catches a mistake. A custom property acts through the
properties that read it: when one of them paints nothing, the two values are
compared in that property's grammar.

## The two comparisons

Two tools answer the question, and they check each other:

- **The browser render**, `cascade diff --browser --html PAGE A.css B.css`,
  loads the page under each sheet, takes screenshots and compares them. Where
  pixels differ, it lists the computed values of the elements under them, so
  the report points at a property. This is the verdict, but it only covers
  the rules the page actually uses.
- **The canonical diff**, `cascade diff --diff=canonical A.css B.css`, needs no
  page. It normalises both sheets and reports every rule or declaration that
  could compute differently. It covers the whole sheet, but it can be wrong in
  either direction, so each entry it lists is a candidate for the browser to
  confirm. By default it assumes the evergreen browsers `cascade --minify`
  targets, and `--enforce-spec` drops that assumption.

When the two disagree, the table says where the bug is:

| The browser | The canonical diff | Where to fix it |
|---|---|---|
| renders differently | anything | `tw` |
| renders the same | lists a difference | nothing, unless the property paints nothing; an entry the diff could have ruled out is a `cascade` over-report, to file with a reproducer |
| renders differently | lists nothing | `cascade` under-reports; this is the worse case, since every check that trusts the diff missed it |

## What runs in `dune runtest`

The browser checks need node and a headless Chromium (found through `NODE`
and `CHROME`, or in the usual places). The Tailwind checks need the pinned
`tailwindcss` CLI, which `npm ci` installs from `package-lock.json`. A check
whose tool is missing is skipped with a message. CI sets `TW_BROWSER_TESTS=1`
and `TW_TAILWIND_TESTS=1`, which turn those skips into failures.

- **Project entrypoints, `test/parity/corpus/`.** Each `NAME.css` there is a
  complete Tailwind entrypoint. `corpus_check.ml` runs
  `tw --input-css NAME.css PAGE --diff --html PAGE` on it. The page is
  `NAME.html` or, when there is no such file, one built from the classes its
  `@source inline("...")` names. To add a case, drop a file in the directory.
  The cases cover what single classes do not, such as a project theme, custom
  variants, `@apply` and a prefixed build.
- **Rendering per class.** Nine test suites render their classes under both
  sheets. Each class gets its own element containing some text and a bar as
  wide as its content box, so a property that affects the box shows up in the
  screenshot; an empty element would paint nothing. Two classes that set the
  same property also share an element, so an ordering mistake shows up there.
  Each run keeps its page and sheets under `tmp/browser/`, which it creates.
- **Tailwind's own tests, `test/upstream/`.** `utilities.txt` and
  `variants.txt` are extracted from the v4.3.3 tag by `extract_tests.ml`, and
  every class Tailwind accepts must compile the same way in `tw`.
- **Tests per utility, `test/test_<module>.ml`.** A class Tailwind has no test
  for gets one here. `Test_helpers.check_ordering_matches` compiles the classes
  with both tools and compares them canonically. Where the diff lists a
  difference, it renders both sheets.
- **Examples, `examples/*/dune`.** Nine example projects are compiled by both
  tools and compared canonically; where the diff lists a difference, both
  sheets are rendered over the example page.
- **Rule order, `test/parity/dune`.** Tailwind fixes the order of utilities
  even where the order cannot change the page, and the canonical diff ignores
  such reorders. This check counts how many rules would have to move for `tw`'s
  order to match Tailwind's in `@layer utilities` and `@layer components`. The
  count is pinned at zero.

Where a check runs both comparisons, the canonical diff only picks what to
render. A render that paints the same settles what the diff lists, except a
difference on a property that paints nothing. `Parity_compare.unpainted` in
`lib/tools/` names those properties. They are `cursor`, the pointer and
selection properties, scrolling, transitions and animations.

## Comparing against tailwindcss.com

The Tailwind website uses far more class combinations than any fixture. Its
class list and entrypoint are committed under `test/parity/`: `classlist.txt`
holds every class the site uses, `globals.css` is the entrypoint `tw`
compiles, and `ref-entry.css` is the same entrypoint told to read only
`classlist.txt`, which Tailwind compiles.

<!-- $MDX skip -->
```sh
sh test/parity/measure.sh                           # canonical diff and size
TW_PARITY_RENDER="0 50" sh test/parity/measure.sh   # also render classes 0 to 49
```

The script builds both tools from the workspace and writes its outputs to the
directory `TW_PARITY_OUT` names, by default `tmp/parity/`, which it creates.
It prints both minified sizes and the canonical diff, and it fails if `tw`'s
minified sheet is the larger one.

With `TW_PARITY_RENDER`, it also renders one batch of classes, here 50. Each
class sits on its own element, inside a wrapper carrying every `group` name the
list uses and after a sibling carrying every `peer` name. Variants that test an
ancestor's attribute or class, such as `group-data-[checked]:` or
`in-[.dark]:`, match on neither side, so the render does not exercise them. A
batch of 50 is rendered at twelve viewport widths and in thirteen states. The
list has 97 such batches and each run takes a minute or two, so the full
render is run by hand.

## Investigating a difference

Start small:

<!-- $MDX skip -->
```sh
dune exec -- tw --single="hover:bg-blue-600" --diff
mkdir -p tmp && echo '<div class="bg-blue-500 hover:bg-blue-600">x</div>' > tmp/page.html
dune exec -- tw -s "bg-blue-500 hover:bg-blue-600" --diff --html tmp/page.html
dune exec -- tw -i app.css page.html --diff --html page.html
```

Use `--single=` for a class that starts with `-`. With `--html`, the canonical
report comes first and the render second, and every class compared must appear
in the page. `tw` then exits 0 when the page renders the same, unless the diff
lists a property that paints nothing, in which case it exits 1. It also exits
1 when the render differs, and 2 when the render could not run.

With both sheets already on disk,
`cascade diff --browser --html PAGE tailwind.css tw.css` runs the same render.
It exits 0 when the pages match, 1 when they differ, and 2 when no browser
ran.

An entry in the canonical diff is a lead, not yet a bug. Cut it down to the
classes involved and render them over a page that contains them, with the
markup their variants look for. Then file it according to the table above. Run
the reduced case once more before trusting it. Shrinking the input can drop
the thing under test while keeping its syntax, and a reduction that no longer
shows the original difference answers a different question.

A few things regularly mislead:

- **`added` means "only in the second file".** `cascade diff A B` shows A as
  `---` and B as `+++`. `measure.sh` passes `tw` first, so `added` means
  Tailwind emits something `tw` does not.
- **The summary counts containers, not rules.** "3 changed containers" can
  hide a hundred rules. `--limit=none` prints them all.
- **`tw --diff` minifies both sides**, `tw` with cascade and Tailwind with
  lightningcss, and `--optimize` applies to both when given. Part of a
  difference can therefore be one minifier against the other. Before calling
  something a `tw` bug, compile both sheets unminified and compare them with
  `cascade diff --diff=canonical`.
- **A reorder the canonical diff ignores can still be a `tw` bug**, because
  Tailwind fixes an order the page does not depend on.
  `Test_helpers.check_class_order` checks order within a family, and the
  rule-order check above checks where each family sits.
- **A reorder the canonical diff lists may paint nothing.** The diff flags two
  rules that set the same property and might match the same element, without
  checking whether they do. The browser decides.
- **The canonical diff dedupes `@property`.** A sheet that emits one
  `@property` many times compares equal to one that emits it once. Count them
  in the raw sheets, `grep -o '@property [^{ ]*' SHEET | sort | uniq -c`, and
  compare the top-level statement kinds of both sheets.
- **A block of reordered `@property` rules is not a target.** Their order has
  no cascade effect, and Tailwind's emission order is neither first-usage order
  nor source order. Read past such a block to the difference underneath it.
- **Use the cascade built in this workspace.** `%{bin:cascade}` and
  `measure.sh` do; an older cascade from an opam switch reports differences
  that are not there.

## Common causes

Check a new utility family against these five mistakes:

- **A theme variable that does not exist.** The utility writes
  `var(--<family>-<name>)` but no `@theme` declares it. Write the literal
  value instead.
- **A bad value replaced by a plausible one**, such as `0` for a `calc()` the
  reader declined. A bracket no reader takes is written out as the author
  wrote it, as [token-stream-contract.md](token-stream-contract.md) describes.
- **A selector rebuilt from the bare class name**, which throws away what an
  inner variant had already added. Build on the incoming selector instead, as
  `route_regular` in `lib/rule.ml` does.
- **A palette colour looked up only in `Scheme.hex_color`.** That table holds
  per-render overrides and is empty by default, so the lookup fails and the
  fallback is wrong.
- **A class name printed back from its parsed value.** The class name is also
  the selector that must match the HTML, so it must come out exactly as
  written. The number printer drops a leading zero, so `min-[0.5ch]:flex`
  printed back would be `.min-\[\.5ch\]\:flex`. Test a new family with a value
  the printer would respell, and check the selector as well as the
  declaration.

## Known differences

- **Placeholder classes on the Tailwind site.** Its documentation contains
  literal placeholders, so the class list holds 148 names such as
  `blur-[<value>]` and `shadow-[<value>]`, plus `bg-[--brand-color]` (v3
  syntax). Both tools write the placeholder out as a declaration no browser
  accepts. cascade drops such a declaration as a browser would, with a parse
  warning each, so it adds nothing to the canonical diff.
- **`justify-baseline` and `font-stretch-[<value>]`.** Tailwind emits
  `justify-content: baseline` and `font-stretch: <value>`, which no browser
  accepts, and `tw` refuses both classes. Both pages render the same.
- **The size comparison is also a minifier comparison.** cascade folds
  `calc()` only when the result is exact, so the typography plugin keeps
  `line-height: calc(28/18)` where lightningcss writes `1.55556`.

Anything else the site comparison reports is worth investigating, and so is
any of these differences disappearing.
