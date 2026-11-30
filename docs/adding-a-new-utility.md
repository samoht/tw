# CSS variables in utilities

A Tailwind v4 utility sets and reads CSS variables in one of four patterns.
`lib/var.mli` gives three constructors for them, `Var.theme`,
`Var.property_default` and `Var.channel`. This page describes the patterns,
how the build turns them into layers, and the mistakes to avoid. The module
shape of a utility family is in `lib/utility.mli`.

## The four patterns

**Pattern 1, theme variables.** A design token such as `--text-xl: 1.25rem` or
`--font-weight-bold: 700`. It is set once in `@layer theme`, under
`:root, :host`, and utilities read it. Declare it with
`Var.theme kind name ~order:(group, index)` and set it with `Var.binding`.

**Pattern 2, property-default variables.** A variable with an `@property`
default that some utilities set and others only read, such as
`--tw-border-style`, whose default is `solid`. Declare it with
`Var.property_default kind ~initial name`. A utility that sets it uses
`Var.binding`. A utility that only reads it uses `Var.reference` and passes
`~property_rules:(Var.property_rules var)` to `Style.style`. The build then
emits the `@property` rule at top level and the default in
`@layer properties`.

**Pattern 3, channel variables.** Several utilities each set one variable and
an aggregating declaration reads them all, as `--tw-blur` and
`--tw-brightness` feed `filter`. Declare each with `Var.channel kind name`. A
contributing utility sets its channel with `Var.binding`, and the aggregator
reads each one with `Var.reference_with_fallback`. A channel gets an
`@property` rule only under `~needs_property:true`.

**Pattern 4, always-set variables.** A `Var.channel` that every utility of the
family both sets and reads in the same rule, such as `--tw-font-weight`. There
is no separate aggregator.

To choose, ask these questions in order:

1. Is it a design token shared across utilities? Pattern 1.
2. Does it need a default that some utilities override? Pattern 2.
3. Do several utilities each contribute a part of one value? Pattern 3.
4. Otherwise, pattern 4.

## The `Var` functions

- `Var.binding var value` is a pair `(declaration, reference)`. The
  declaration sets the variable and the reference reads it.
- `Var.reference var` is a reference with no declaration. It takes a
  `property_default` variable only, whose `@property` default stands in for the
  value.
- `Var.reference_with_fallback var value` is a reference to a theme or channel
  variable with an explicit fallback.
- `Var.property_rule var` is `Some rule` when the variable has `@property`
  metadata. `Var.property_rules` is the same for a `property_default`, with
  `Css.empty` for `None`, ready to pass as `~property_rules`.

## Examples

`Style.style` takes declarations only. The class name lives in the module's
`Handler`, which maps a variant to its class through `to_class` and back through
`of_class`.

### Pattern 1: theme variables

```ocaml
(* Define theme variables with explicit ordering *)
let text_xl_size_var = Var.theme Css.Length "text-xl" ~order:(6, 8)
let text_xl_lh_var = Var.theme Css.Line_height "text-xl--line-height" ~order:(6, 9)

(* Set theme values once *)
let size_def, size_var = Var.binding text_xl_size_var (Rem 1.25)
let lh_def, lh_var = Var.binding text_xl_lh_var (Rem 1.75)

(* Utility references theme variables *)
let text_xl =
  Style.style [
    size_def; lh_def;
    font_size (Var size_var);
    line_height (Var lh_var)
  ]
```

### Pattern 2: property-default variables

```ocaml
(* Variable with @property default *)
let border_style_var =
  Var.property_default Css.Border_style ~initial:Solid "tw-border-style"

(* Setting utility - changes the variable *)
let border_solid =
  let decl, var_ref = Var.binding border_style_var Solid in
  Style.style [ decl; border_style (Var var_ref) ]

(* Referencing utility - uses @property default *)
let border =
  let var_ref = Var.reference border_style_var in
  Style.style ~property_rules:(Var.property_rules border_style_var) [
    border_style (Var var_ref);
    border_width (Px 1.)
  ]
```

### Pattern 3: channel variables

```ocaml
(* Individual channel variables *)
let translate_x_var = Var.channel Css.Length "tw-translate-x"
let rotate_var = Var.channel Css.Angle "tw-rotate"
(* For channels that need @property defaults, use property_default instead *)
let scale_var = Var.property_default Css.Number_percentage ~initial:(Num 1.0) "tw-scale"

(* Contributing utilities set their channels *)
let translate_x_4 =
  let decl, _ = Var.binding translate_x_var (Rem 1.) in
  Style.style [ decl ]

let rotate_45 =
  let decl, _ = Var.binding rotate_var (Deg 45.) in
  Style.style [ decl ]

(* Aggregator utility combines all channels - use reference_with_fallback for channels *)
let transform_all =
  let tx_ref = Var.reference_with_fallback translate_x_var Zero in
  let rot_ref = Var.reference_with_fallback rotate_var (Deg 0.) in
  let scale_ref = Var.reference scale_var in  (* property_default has built-in default *)
  Style.style [
    transform (List [
      Translate_x (Var tx_ref);
      Rotate (Var rot_ref);
      Scale_x (Var scale_ref)
    ])
  ]
```

### Pattern 4: always-set variables

```ocaml
(* Variable always set when used *)
let font_weight_var = Var.channel Css.Font_weight "tw-font-weight"

(* Every utility sets and uses it *)
let font_bold =
  let decl, var_ref = Var.binding font_weight_var (Weight 700.) in
  Style.style [
    decl;
    font_weight (Var var_ref)
  ]

let font_thin =
  let decl, var_ref = Var.binding font_weight_var (Weight 100.) in
  Style.style [
    decl;
    font_weight (Var var_ref)
  ]
```

## Layer assembly

`lib/build.ml` assembles the layers, and `lib/build.mli` documents the result.

- `theme_layer_of` scans the styles in use, extracts the declarations made from
  `Var.theme` variables, adds the font families the base layer reads, and
  emits them under `@layer theme` in `:root, :host`.
- `properties_layer` emits `@layer properties`. It holds a single `@supports`
  block that gives each registered variable its default on
  `*, ::before, ::after, ::backdrop`. The `@property` rules follow the layers.
  They are the rules utilities pass as `~property_rules`, plus one for each
  variable a utility sets whose constructor asked for it.
- `base_layer` wraps the Preflight rules in `@layer base` and adds the
  `@supports` rule for the placeholder colour.
- `@layer components` is empty by default, and utilities render to
  `@layer utilities`.

A rule's place in `@layer utilities` comes from a `(priority, suborder)` pair,
so utilities that conflict resolve in Tailwind's order.

- `Utility.S.priority` groups a whole family, so all padding utilities share
  one. `lib/utility.mli` lists the bands.
- `Utility.S.suborder` orders variants inside the family. It is a plain
  function on the module's variant type, as in `box_sizing.ml`'s
  `let suborder = function Border -> 0 | Content -> 1`.
- `Rule.ordered_outputs` pairs each rule with the pair of the utility that
  built it, and `Sort.compare_indexed_rules` sorts on it with the source index
  as a stable tiebreaker.
- A rule carrying a variant sorts on its variant keys first, and on the pair
  only once those have tied. `lib/sort.mli` describes the key.

`Build.indexed_rules` and `Build.compare_rules` are exposed so that a test can
run the comparator on the rules it really sees, as `test/test_sort.ml` does.

## Debugging a utility

The commands below call `tw` directly. From a checkout without it on `PATH`,
prefix them with `dune exec --`.

<!-- $MDX skip -->
```sh
tw -s <class> --variables            # layers and variables, no base layer
tw -s <class> --variables --base     # with the base layer
tw -s <class> --variables --minify   # minified
```

A style utility sets its variable and reads it back in the same rule:

```sh
$ tw -s border-none --variables
@layer theme, components, utilities;
@layer theme {

}
@layer components;
@layer utilities {
  .border-none {
    --tw-border-style: none;
    border-style: none;
  }
}
```

A selector bug shows up in the minified sheet:

```sh
$ tw -s border-none --variables --minify
@layer theme,components,utilities;@layer theme;@layer components;@layer utilities{.border-none{--tw-border-style:none;border-style:none}}
```

## Pitfalls

### Minified selectors

`.prose :where(p)` and `.prose:where(p)` select different elements, so a
descendant combinator keeps its space when minified. Selector printing is
cascade's (`Css.Selector.to_string ~minify:true`), and a selector the minifier
breaks is fixed there. Check a new utility with `--minify` too.

### Variables are typed, never strings

A `var(...)` reference comes from a typed `Var` made by one of the three
constructors. It is never a string literal or an assembled token string, as in
`Css.custom_property "--tw-shadow" "var(--tw-shadow-color)"` or
`box_shadow (Raw "var(--tw-shadow)")`. A string hides the dependency from the
build, which then cannot resolve the variable or place it in a layer.

A variable whose value holds a stop list or a token stream, such as
`--tw-gradient-stops`, still gets a typed kind. `lib/gradients.ml` declares it
`Var.property_default Gradient_stop ~universal:true`, which registers
`syntax: "*"` while the OCaml value stays typed.

When a value cannot be expressed, extend the type. Every cascade value type
carries a `Var` constructor holding a typed variable reference:

```ocaml
type my_shadow =
  | Shadow of shadow
  | Shadows of shadow list
  | None
  | Var of my_shadow var  (* Standard pattern: Var (no suffix), typed variable *)

let _ : my_shadow = Shadows []
```

The constructor is always named `Var`, never `Var_list` or `Var_composition`.

### A style utility sets the style variable

Only a border style utility (`border-solid`, `border-dashed`) sets
`--tw-border-style`. A width utility (`border`, `border-2`) reads it through
`Var.reference border_style_var` and never sets it. The same split holds in
every family: the style utility sets the variable and the width or size
utility reads it.

### `~property_rules` only on a utility that reads

`~property_rules` makes a utility emit an `@property` rule and its default in
`@layer properties`. A utility that only sets a `property_default` variable,
such as `border-none`, takes none, as the output above shows.

### `@property` syntax for an enumerated value

A variable holding an enumerated value registers with `syntax: "*"`, as
Tailwind does, never with an enumerated syntax such as `"solid" | "dashed"`.
`Css.Border_style` gives `"*"` by itself. For a kind whose typed syntax is
narrower, pass `~universal:true` to `Var.property_default`, as the shadow
variables in `lib/effects.ml` do.

### Theme variable order

The `~order:(group, index)` pair on a theme variable sets its place in
`@layer theme`. The group buckets the family in the order Tailwind emits its
`@theme` block, and the index places the token inside the group. Match the
neighbours of the token you are adding. The pair travels with the variable and
its declarations, so constructing a variable changes no global state. Equal
pairs are allowed. The build breaks such a tie by the order of the project's
`@theme` where it declares both tokens, and by name otherwise.

### Empty fallbacks

The `font-variant-numeric` variables are read with a trailing comma,
`var(--tw-ordinal,)`, as Tailwind v4 writes them. Pass `~fallback:Css.Empty` to
`Var.binding`, or use `Var.reference_with_empty_fallback` where there is
nothing to bind.

## Reference implementations

- Theme variables: the font sizes in `lib/typography.ml`.
- A channel registered with `@property`: the font weight in
  `lib/typography.ml`.
- Setting and reading utilities of one variable: `lib/borders.ml`.
- `Var.reference_with_fallback`: the shadow colours in `lib/effects.ml`.
- Layer assembly: `theme_layer_of` and `properties_layer` in `lib/build.ml`.
- The module shape of a utility family: `lib/utility.mli`.
