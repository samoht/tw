# Prose example

A page styled with `Tw.Prose`, tw's implementation of the Tailwind Typography
plugin. It shows:

- the base `prose` container;
- the size variants `prose-sm`, `prose-lg`, `prose-xl` and `prose-2xl`;
- the colour themes `prose-gray` and `prose-slate`;
- `not-prose`, which excludes a block inside a `prose` container.

Build the page and its stylesheet:

```sh
dune build examples/prose/index.html examples/prose/prose.css
```

Dune copies both files into `examples/prose/`, where `index.html` opens in a
browser. `main.ml` builds the page with `tw.html`, and the stylesheet holds the
rules for the utilities the page carries.
