# Examples

Each example is an OCaml program that builds a page with `tw.html`. It writes
`index.html` and the stylesheet the page needs, and its `runtest` alias compares
that stylesheet with the one Tailwind compiles for the same page.

- `landing/`: a marketing page with gradients and a call to action.
- `dashboard/`: a responsive administration layout.
- `prose/`: article typography in several sizes and colour themes.
- `forms/`: form controls and their validation states.
- `colors/`: palette swatches and alpha variants.
- `layout/`: Flexbox and Grid patterns.
- `modifiers/`: state, group, peer, `has` and ARIA modifiers.
- `animations/`: keyframes, transitions and `@starting-style`.
- `accessibility/`: focus styles, and the contrast and reduced-motion
  preferences.

`index.ml` generates a manual page that links to the nine examples and embeds
each one.

## Build

Build the manual and every example:

```sh
dune build @examples/default
```

Build the page and the stylesheet of one example:

```sh
dune build examples/landing/index.html examples/landing/landing.css
```

Dune copies both files into `examples/landing/`, where `index.html` opens in a
browser.

Compare one example with Tailwind, or all of them with `@examples/runtest`:

```sh
TW_TAILWIND_TESTS=1 dune build @examples/landing/runtest
```

The comparison needs `npx` and the Tailwind pinned by `npm ci`. Without `npx`
it is skipped, and `TW_TAILWIND_TESTS=1` turns that skip into a failure.
[docs/parity.md](../docs/parity.md) describes what it compares.
