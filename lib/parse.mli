(** Readers for the pieces of a class name: numbers, brackets, [var()]
    references and the splits on ['-'] and [':'].

    A reader that can fail reports it as [Error (`Msg _)] or [None] rather than
    raising. *)

val is_digit : char -> bool
(** [is_digit c] is [true] when [c] is an ASCII digit. *)

val decimal_int : string -> int option
(** [decimal_int s] reads the canonical plain-decimal spelling of an integer.
    OCaml-only forms such as [0x10] and [1_0], and redundant leading zeroes, are
    rejected. *)

val decimal_float : string -> float option
(** [decimal_float s] reads a canonical plain-decimal integer or fraction.
    Exponents, digit separators, redundant leading or trailing zeroes, missing
    digits around the decimal point, and magnitudes of [2{^53}] or more, which a
    float no longer holds exactly, are rejected. *)

val fraction : string -> (int * int) option
(** [fraction s] reads a fraction suffix such as ["1/2"] or ["13/17"] as its
    numerator and denominator. Both are plain decimals with no sign and no
    redundant leading zero; the denominator is drawn from no fixed list, and
    zero is a value on either side. *)

val fraction_pct : string -> float option
(** [fraction_pct s] is the percentage Tailwind's [calc(n / m * 100%)] computes
    for the fraction {!fraction} reads from [s], folded to six significant
    figures the way Tailwind's printer folds it. A zero denominator is [None]:
    it has no percentage, and Tailwind writes the division out instead. *)

val fraction_calc : 'a Cascade.Css.calc -> int -> int -> 'a Cascade.Css.calc
(** [fraction_calc hundred n m] is [n / m * hundred], the expression Tailwind
    writes a fraction as, with [hundred] the [100%] leaf of the property's own
    calc type. The browser resolves it exactly, which a percentage folded from
    it cannot do for a non-terminating fraction. *)

val fraction_length : int -> int -> Cascade.Css.length
(** [fraction_length n m] is [calc(n / m * 100%)]. *)

val neg_fraction_length : int -> int -> Cascade.Css.length
(** [neg_fraction_length n m] is [calc(calc(n / m * 100%) * -1)], the spelling
    Tailwind negates a fraction with. *)

val int_pos : name:string -> string -> (int, [> `Msg of string ]) result
(** [int_pos ~name s] is [Ok n] if [s] is a decimal integer [n >= 0], and
    [Error (`Msg msg)] otherwise, with [name] in [msg]. *)

val int_bounded :
  name:string ->
  min:int ->
  max:int ->
  string ->
  (int, [> `Msg of string ]) result
(** [int_bounded ~name ~min ~max s] is [Ok n] if [s] is an integer [n] within
    \[[min];[max]\], and [Error (`Msg msg)] otherwise. *)

val int_any : string -> (int, [> `Msg of string ]) result
(** [int_any s] is [Ok n] for the signed decimal integer [n] that [s] spells,
    and an error otherwise. *)

val spacing_value : name:string -> string -> (float, [> `Msg of string ]) result
(** [spacing_value ~name s] parses spacing values, handling both integers and
    decimals like "0.5", "1.5". A value of [2{^53}] or more is an error, as in
    {!decimal_float}. *)

val is_valid_theme_name : string -> bool
(** [is_valid_theme_name s] is [true] iff [s] is a non-empty theme variable name
    without ['/']. A value containing ['/'] is an invalid class suffix, not a
    theme reference. *)

val ( >|= ) : ('a, 'e) result -> ('a -> 'b) -> ('b, 'e) result
(** [r >|= f] is [Result.map f r]. *)

val extract_var_name : string -> string
(** [extract_var_name s] is the name of the [var()] reference [s] without the
    [--] prefix, followed by [", "] and its fallback when it has one. This is
    [s] itself if [s] is not exactly one valid reference. *)

val bracket_close : string -> int option
(** [bracket_close s] is the index of the [\]] closing the [\[] that [s] starts
    with, and [None] when [s] does not start with one or leaves it open. Nested
    brackets are matched.

    A [\]] the value quotes or escapes belongs to the value: strings and the
    backslash escape are read as CSS Syntax 3 sec. 4.3 reads them, so
    [[background-image:url('a]b')\]] closes on its last bracket. A string left
    open runs to the end of [s], so nothing after it closes the bracket. *)

val is_bracket_value : string -> bool
(** [is_bracket_value s] is [true] iff [s] is one bracket-wrapped value. The
    closing bracket has to be the last character, so a suffix carrying a second
    bracket - one bracket with a bracket modifier, or two brackets in a row - is
    not one bracket value. It is {!bracket_close} landing on the last character,
    and reads quotes and escapes the same way. *)

val bracket_inner : string -> string
(** [bracket_inner s] is the inside of the bracket-wrapped [s]: ["foo"] for
    ["[foo]"]. This is [s] itself if [s] is not bracket-wrapped. *)

val decode_underscores : string -> string
(** [decode_underscores s] turns the [_] of an arbitrary value into a space, and
    [\_] into a literal underscore.

    The argument list of a [url()] is left as written, because a [_] there is
    part of a file name: [image-set(url('a_b.png')_1x)] keeps the first
    underscore and gives the second a space.

    The first argument of a [var()] or a [theme()] keeps its bare [_] too,
    because it names a custom property, while [\_] there still unescapes. The
    rest of the call reads normally, so [var(--a_b,_c_d)] is [var(--a_b, c d)].

    A name is matched on the word itself or on one ending in [_url], [_var] or
    [_theme], since a class writes a space as [_]: the whole of [0_0_0_var] is
    one function name, and [shadow-[0_0_0_var(--my_var)]] keeps the property it
    references. So [myurl(a_b)] and [a-url(a_b)] decode their arguments. *)

val unescape_underscores : string -> string
(** [unescape_underscores s] turns the [\_] of an arbitrary value into a literal
    underscore and leaves a bare [_] alone. This is the reading a property name
    takes: [[--my\_var:red]] and [[--my_var:red]] both declare [--my_var], where
    {!decode_underscores} would give the first a space. *)

val encode_underscores : string -> string
(** [encode_underscores s] writes a decoded value back into the arbitrary
    spelling a class name carries, turning a space into [_] and an underscore
    into [\_]. It is the inverse of {!decode_underscores}, which is what a
    utility holding its value decoded needs to name itself. *)

val decode_arbitrary_value : string -> string
(** [decode_arbitrary_value s] decodes Tailwind arbitrary-value syntax into a
    CSS value string suitable for Cascade readers. This converts underscores to
    spaces, writes the value of a [--spacing()] or [--alpha()] call in its place
    wherever it stands outside a quoted string, and normalizes omitted
    whitespace around binary [+] and [-] operators inside CSS math functions
    such as [calc()]. An [--alpha()] call missing either half stays as written,
    for {!holds_unresolved_call} to refuse. *)

val url_token : string -> string option
(** [url_token s] is the URL that [s], read as one whole CSS [url()] token,
    names, with quotes and escapes resolved: [url(a\]b)], [url(a\\\]b)] and
    [url('a\]b')] all name [a\]b]. [None] when [s] is not one whole token.

    A utility holding a [url()] as it was written reads it back through this
    rather than slicing the file name out of the text, which would carry the
    backslash of an escape into the value. *)

val normalize_css_math_operators : string -> string
(** [normalize_css_math_operators s] inserts the spaces CSS math functions
    (calc/min/max/...) require around binary [+] and [-], e.g.
    [calc(var(--a)-var(--b))] becomes [calc(var(--a) - var(--b))]. *)

val arbitrary_length : string -> Cascade.Css.length option
(** [arbitrary_length s] reads the inside of an arbitrary value as a CSS length.
    [s] goes through {!decode_arbitrary_value} first, so underscores, [calc()]
    and [--spacing()] all read; the whole CSS length grammar is accepted, not a
    hand-picked subset of units. This is [None] when [s] is not a length. *)

val arbitrary_length_percentage : string -> Cascade.Css.length_percentage option
(** [arbitrary_length_percentage s] reads the inside of an arbitrary value as a
    CSS [<length-percentage>]. It is {!arbitrary_length} narrowed to the values
    that spelling admits: the keywords the length reader also accepts ([auto],
    [none], [max-content], ...) and a unitless number are [None], because
    neither is a length-percentage. *)

val is_ident : string -> bool
(** [is_ident s] is [true] when [s] is a CSS identifier, as a custom-ident or a
    property name written in an arbitrary value has to be. Delegates to
    {!Cascade.Syntax.is_ident}, which is the CSS Syntax 3 grammar: a bare [-], a
    [-] before a digit, and a leading digit all open no ident. *)

val is_declaration_value : string -> bool
(** [is_declaration_value s] is [true] when [s] can be the whole value of one
    declaration: no top-level [;], no unmatched closing bracket, and no
    unterminated function, block or string (CSS Syntax 3 (ED) sec. 7.2).

    A bracket value that fails this ends the declaration it is written into, or
    swallows the rest of the rule, so the class carrying it is refused rather
    than emitted. {!Cascade.Css.custom_property} takes the same values and
    raises on the rest. *)

val data_type_hint : string -> (string * string) option
(** [data_type_hint inner] splits a bracket's inner text at a data-type hint:
    [Some (hint, value)] when [inner] opens with a run of [a-z] and [-] closed
    by a [:], and [None] when it does not, so the whole of [inner] is the value.

    The hint chooses which longhand the class lands in and says nothing about
    the value, so a family that does not know the hint still writes what follows
    it into its last resort. Only the leading run is the hint's name:
    [color:red:blue] leaves [red:blue] whole, an upper-case letter or a digit
    ends the run without a hint, so [FOO:5] and [a1:5] are values, and a [:]
    inside a function call belongs to the value, so [url(http://x/a.png)] is a
    URL.

    A [hint] of [""], which is a bracket opening with [:], names no utility at
    all: {!arbitrary_declaration_value} is where that is refused. *)

val value_after_hint : string -> string option
(** [value_after_hint inner] is what a family's own reader sees: [inner] with
    any {!data_type_hint} taken off, and [None] for a bracket whose hint is
    empty, which names no utility.

    A family whose bracket reader is typed calls this before reading, so the
    hint chooses the longhand and the reader is handed only the value. A family
    that falls through to a token stream gets the same peel from
    {!arbitrary_declaration_value}; calling both peels twice. *)

val holds_unresolved_call : string -> bool
(** [holds_unresolved_call s] is [true] when a [theme()], [--theme()] or
    [--alpha()] function token stands in [s]. Such a call is resolved before a
    family's reader sees the bracket, so one that survived is a lookup that
    declined, and Tailwind names no utility for it. A name spelled inside a
    string or a comment is no call. *)

val arbitrary_declaration_value : string -> string option
(** [arbitrary_declaration_value s] is the CSS declaration value that [s], the
    inside of a Tailwind bracket, decodes to: the text after any
    {!data_type_hint}, which has to hold something other than blank space.
    Values that can terminate or swallow the declaration are [None], as is a
    bracket whose hint is empty.

    A value that {!holds_unresolved_call} is also [None]. *)

val wrap_declaration_value :
  before:string -> after:string -> string -> string option
(** [wrap_declaration_value ~before ~after value] safely embeds a declaration
    value between generated tokens. In particular, it closes a comment that was
    implicitly closed by the end of [value], so that comment cannot swallow
    [after]. *)

val negated_declaration_value : string -> string option
(** [negated_declaration_value value] is [calc(value * -1)], which is how
    Tailwind negates a bracket's declaration value whatever it holds. [None]
    when [value] cannot stand inside the call, as {!wrap_declaration_value}
    answers. *)

val color_mix_fallback :
  resolve:(string -> string option) -> string -> string option
(** [color_mix_fallback ~resolve value] is what a browser without [color-mix()]
    reads for the declaration value [value], as Tailwind's polyfill writes it in
    the open before the value itself behind the [color-mix()] supports guard.
    Each [color-mix()] in [value], at any depth, is judged on its own: one
    holding [currentcolor], or a [var()] reading a custom property the theme
    does not bind, is replaced by its first colour, the one token or call after
    its first comma; one holding only [var()] references the theme binds has
    each inlined with the value it binds, followed through a chain of
    references, and its space respelled as [srgb] when it named one of the wide
    ones. [resolve name] is the value the theme binds the custom property
    [--name] to. [None] when no call needs the polyfill: a mix a browser
    resolves on its own, or no mix at all, which Tailwind writes as it is. *)

val alpha_mix : alpha:Cascade.Css.percentage -> string -> string option
(** [alpha_mix ~alpha value] is the token-stream colour [value] under the alpha
    [alpha], spelled as an [--alpha()] call expands:
    [color-mix(in oklab, value alpha, transparent)], with [alpha] a percentage
    or the custom property a modifier reads. [None] when [value] cannot stand
    inside a declaration, as {!wrap_declaration_value} answers. *)

val opaque_declaration : string -> string -> Cascade.Css.declaration option
(** [opaque_declaration property value] preserves one non-empty,
    declaration-safe value verbatim. It implements Tailwind's token-stream
    contract for arbitrary utilities, which deliberately emits some values that
    are invalid for [property]. *)

val is_number : string -> bool
(** [is_number s] is [true] when [s] is a number as Tailwind spells one: an
    optional sign, digits with at most one point and a digit after it, and an
    optional exponent. [1.5], [.5], [-2] and [1e3] are numbers; [1.], [0x10] and
    [10px] are not. *)

val holds_math_function : string -> bool
(** [holds_math_function s] is [true] when one of the math function names
    Tailwind knows ([calc], [min], [clamp], ...) stands right before a [(]
    anywhere in [s]. Tailwind reads such a bracket as a number or a length
    whatever the rest of it holds, so this is the test that routes it. *)

val is_length : string -> bool
(** [is_length s] is [true] when Tailwind infers [s] to be a length: an
    {!is_number} followed by one of the absolute, font-relative, viewport or
    container units, a [--spacing()] call, or a value that
    {!holds_math_function}. [1e3px] is a length; [1E] and [10%] are not. *)

val is_percentage : string -> bool
(** [is_percentage s] is [true] when Tailwind infers [s] to be a percentage: an
    {!is_number} followed by [%], or a value that {!holds_math_function}. *)

val starts_with_math_function : string -> bool
(** [starts_with_math_function s] is [true] when [s] opens with a CSS math
    function ([calc], [min], [max], [clamp], ...). A utility whose bracket takes
    either a length or a colour reads this to classify one that starts with a
    function call: a math function stands for the value it computes, so it is on
    the numeric side. *)

val is_var : string -> bool
(** [is_var s] is [true] when the whole of [s] is one [var()] call: the paren
    that opens it closes at the end of [s], with brackets, quoted strings and
    escapes inside it read as the tokeniser reads them. [var(--a)] and
    [var(--a,var(--b))] are one call; [var(--a) 1px] and [var(--a),foo] are not.
    Works on inner bracket content (without surrounding brackets). *)

val is_bracket_var : string -> bool
(** [is_bracket_var s] is [true] iff [s] is one bracket-wrapped [var()]
    reference, such as ["[var(--value)]"]. *)

val call_body : string -> string -> string option
(** [call_body name s] is the text between [name(] and the [)] that ends [s],
    when [s] is one such call: [call_body "--spacing" "--spacing(4)"] is
    [Some "4"]. The body comes back as written, blank or empty included; [None]
    when [s] is not the call. *)

val alpha_call : string -> (string * string) option
(** [alpha_call s] reads Tailwind's [--alpha(<color>/<alpha>)]: the colour and
    the alpha it is mixed with, each trimmed. The separating slash is the first
    one outside any parentheses, so a colour carrying its own, as
    [oklch(1 0 0 / 50%)] does, still reads. A bare number is the fraction
    Tailwind scales to a percentage, so [0.2] reads as [20%] and [1] as [100%];
    every other alpha is as written. [None] when [s] is not the call, has no
    slash, or leaves either side empty, which Tailwind refuses. *)

val is_css_color_fn : string -> bool
(** [is_css_color_fn s] is [true] iff [s] looks like a CSS color function call
    such as ["rgba(...)"], ["hsl(...)"], or ["oklch(...)"]: the part of [s]
    before its first ['('] names a function
    {!Cascade.Css.Properties.is_color_function} recognises - a colour syntax
    fixes, case-insensitively. *)

val is_bare_var : string -> bool
(** [is_bare_var s] is [true] iff [s] has the shape of a bare var reference,
    ["(--name)"]: an opening parenthesis and [--], at least one more character,
    and a closing parenthesis. *)

val bare_name : string -> string option
(** [bare_name s] is the name after the [--] a custom property starts with:
    [Some "x"] for ["--x"]. [None] for an [s] that does not start with [--], or
    is only that. *)

val bare_var_inner : string -> string
(** [bare_var_inner s] extracts the inner content from ["(--name)"], returning
    ["--name"]. *)

val split_class : string -> string list
(** [split_class class_name] splits a class name on ['-'] but treats ['[...]']
    and ['(...)'] as atomic, so brackets and parentheses containing dashes are
    preserved. E.g. ["m-[var(--value)]"] becomes [["m"; "[var(--value)]"]]. *)

val split_on_colon : string -> string list
(** [split_on_colon s] splits a variant chain on [':'] but treats ['[...]'] and
    ['(...)'] as atomic, so a colon inside an arbitrary value or a shorthand var
    reference (e.g. ["hover:bg-[color:var(--x)]"]) is not read as a variant
    separator. Always yields (colon count + 1) tokens: e.g. ["hover:focus:p-4"]
    becomes [["hover"; "focus"; "p-4"]], and a string with no unbracketed colon
    becomes a single-element list. *)

val shadow : string -> Cascade.Css.shadow option
(** [shadow s] reads [s] as a box-shadow list the way Tailwind does: the lengths
    are taken and what is left is the colour, so a trailing [var()] in a length
    slot is the colour ([0 1px 2px var(--c)] paints with [--c]). [None] when [s]
    is not a shadow. *)

(** {1 Arbitrary shadows} *)

(** The colour token of one arbitrary shadow layer, as the class spelled it. *)
type shadow_colour =
  | Hex_token of string  (** a [#] spelling, kept as written *)
  | Var_token of string  (** a [var()] reference, kept as written *)
  | Colour of Cascade.Css.color  (** a colour function, read *)
  | No_colour  (** the layer names no colour *)

val shadow_layer : string -> (Cascade.Css.length list * shadow_colour) option
(** [shadow_layer s] scans the inside of one shadow bracket the way the shadow
    families read it: a [#] token or a [var()] is the colour, kept as written; a
    colour function, which may span several tokens, goes through the colour
    reader; every other token has to be a length. The lengths come back in the
    order written, and how many a family takes is the family's own business.
    [None] when a token is neither, or the [#] token is no hex. [s] goes through
    {!decode_underscores} first. *)

val looks_like_image : string -> bool
(** [looks_like_image s] is Tailwind's [image] data-type inference: every
    top-level comma-separated part of [s] that is no [var()] opens with [url(],
    a gradient or an image function, and at least one part does. *)

val split_top_level : char -> string -> string list
(** [split_top_level sep s] splits [s] on [sep] where no bracket or string is
    open, so a [sep] inside [(...)], [[...]], [{...}], a quoted string or
    escaped by a backslash stays in its piece. Always yields one piece more than
    the separators it split on; a closing bracket with no opener is passed over.
*)

val replace_shadow_colours : (string -> string) -> string -> string
(** [replace_shadow_colours wrap value] is the shadow list [value] with the
    colour token of each layer replaced by [wrap token]. The colour is the first
    hex, named colour or colour function in the layer; failing that, in a layer
    holding two lengths or more, it is the one token that is neither a length
    nor a keyword, and a layer with no such token gets [wrap "currentcolor"]
    added at its end. A layer that matches none of these stays as written.
    Tailwind picks the colour of a shadow it does not parse this way. *)
