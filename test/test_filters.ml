open Alcotest

let check = Test_helpers.check_handler_roundtrip (module Tw.Filters.Handler)

(* Every filter utility re-declares the whole [filter] chain, so a declaration
   list that names one channel ends with this. *)
let chain =
  "filter: var(--tw-blur,) var(--tw-brightness,) var(--tw-contrast,) \
   var(--tw-grayscale,) var(--tw-hue-rotate,) var(--tw-invert,) \
   var(--tw-saturate,) var(--tw-sepia,) var(--tw-drop-shadow,)"

let chain_min =
  "filter:var(--tw-blur,)var(--tw-brightness,)var(--tw-contrast,)var(--tw-grayscale,)var(--tw-hue-rotate,)var(--tw-invert,)var(--tw-saturate,)var(--tw-sepia,)var(--tw-drop-shadow,)"

(* The backdrop chain, which every backdrop-* utility re-declares twice: once
   aliased for WebKit, once not. *)
let backdrop_chain_min =
  "var(--tw-backdrop-blur,)var(--tw-backdrop-brightness,)var(--tw-backdrop-contrast,)var(--tw-backdrop-grayscale,)var(--tw-backdrop-hue-rotate,)var(--tw-backdrop-invert,)var(--tw-backdrop-opacity,)var(--tw-backdrop-saturate,)var(--tw-backdrop-sepia,)"

let test_blur () =
  check "blur-sm";
  check "blur-2xl"

(* drop-shadow-xs is a v4.3.1 default size (0 1px 1px, alpha .05); it
   round-trips and references the --drop-shadow-xs theme token. *)
let test_drop_shadow_xs () =
  check "drop-shadow-xs";
  let css =
    Tw.to_css [ Result.get_ok (Tw.of_string "drop-shadow-xs") ]
    |> Tw.Css.to_string ~minify:true
  in
  (* The whole list, which also says the size channel carries the shadow the
     token expands to rather than only referencing it. *)
  Test_helpers.check_declarations ~minify:false "drop-shadow-xs"
    [
      "--tw-drop-shadow-size: drop-shadow(0 1px 1px \
       var(--tw-drop-shadow-color, #0000000d))";
      "--tw-drop-shadow: drop-shadow(var(--drop-shadow-xs))";
      chain;
    ];
  (* The token's own binding is a :root declaration, which the list above leaves
     out by design, so this one stays a substring. *)
  Alcotest.(check bool)
    "emits --drop-shadow-xs default" true
    (Astring.String.is_infix ~affix:"--drop-shadow-xs:" css)

(* drop-shadow-<color> resolves the palette colour itself for the fallback, so
   the default theme (which declares no hex colours) still gets one. The
   fallback is what a browser without color-mix reads, so it has to be a plain
   hex rather than a mix of its own. *)
let test_drop_shadow_color () =
  (* [--tw-drop-shadow-color] alone said a declaration with that name existed,
     and [color-mix] said some declaration somewhere used one. Both are the
     enhancement arm; the whole list names the fallback beside it, which is what
     a browser without color-mix reads. *)
  Test_helpers.check_declarations ~minify:false "drop-shadow-red-500"
    [
      "--tw-drop-shadow-color: oklch(63.7% .237 25.331)";
      "--tw-drop-shadow-color: color-mix(in oklab, var(--color-red-500) \
       var(--tw-drop-shadow-alpha), transparent)";
      "--tw-drop-shadow: var(--tw-drop-shadow-size)";
    ];
  Test_helpers.check_declarations ~minify:false "drop-shadow-red-500/50"
    [
      "--tw-drop-shadow-color: #fb2c3680";
      "--tw-drop-shadow-color: color-mix(in oklab, color-mix(in oklab, \
       var(--color-red-500) 50%, transparent) var(--tw-drop-shadow-alpha), \
       transparent)";
      "--tw-drop-shadow: var(--tw-drop-shadow-size)";
    ];
  (* A modifier reading a custom property mixes that property into the guarded
     value; the palette arm folded it to a percentage, which a var() has none
     of, so the inner mix said [100%]. The fallback has no percentage to fold
     into a hex either, so it is the colour as the bare utility writes it. *)
  Test_helpers.check_declarations ~minify:false "drop-shadow-red-500/(--o)"
    [
      "--tw-drop-shadow-color: oklch(63.7% .237 25.331)";
      "--tw-drop-shadow-color: color-mix(in oklab, color-mix(in oklab, \
       var(--color-red-500) var(--o), transparent) \
       var(--tw-drop-shadow-alpha), transparent)";
      "--tw-drop-shadow: var(--tw-drop-shadow-size)";
    ];
  (* The whole list here, which is the one whose fallback this file pins: the
     unguarded arm is a plain hex, because a browser without color-mix reads it
     and cannot read a mix of its own. The enhancement arm and the size
     reference travel with it. *)
  Test_helpers.check_declarations ~minify:false "drop-shadow-blue-500/50"
    [
      "--tw-drop-shadow-color: #3080ff80";
      "--tw-drop-shadow-color: color-mix(in oklab, color-mix(in oklab, \
       var(--color-blue-500) 50%, transparent) var(--tw-drop-shadow-alpha), \
       transparent)";
      "--tw-drop-shadow: var(--tw-drop-shadow-size)";
    ]

(* drop-shadow/<n> recolours the default shadow, which is a two-layer stack, so
   both layers carry the modifier's alpha as their fallback, with no reference
   to the theme token. *)
let test_drop_shadow_opacity_keeps_both_layers () =
  (* The whole list, which is where "not the theme reference" is said and which
     places both layers on the class. *)
  Test_helpers.check_declarations "drop-shadow/50"
    [
      "--tw-drop-shadow-alpha:50%";
      "--tw-drop-shadow-size:drop-shadow(0 1px 2px \
       var(--tw-drop-shadow-color,oklab(0%0 0/.5)))drop-shadow(0 1px 1px \
       var(--tw-drop-shadow-color,oklab(0%0 0/.5)))";
      "--tw-drop-shadow:drop-shadow(0 1px 2px #0000001a)drop-shadow(0 1px 1px \
       #0000000f)";
      chain_min;
    ]

(* A fractional opacity modifier keeps its fraction: drop-shadow/12.5 -> alpha
   12.5%, not the truncated 12%. *)
let test_drop_shadow_fractional_alpha () =
  (* The fraction has to survive into the size channel too. *)
  Test_helpers.check_declarations "drop-shadow/12.5"
    [
      "--tw-drop-shadow-alpha:12.5%";
      "--tw-drop-shadow-size:drop-shadow(0 1px 2px \
       var(--tw-drop-shadow-color,oklab(0%0 0/.125)))drop-shadow(0 1px 1px \
       var(--tw-drop-shadow-color,oklab(0%0 0/.125)))";
      "--tw-drop-shadow:drop-shadow(0 1px 2px #0000001a)drop-shadow(0 1px 1px \
       #0000000f)";
      chain_min;
    ]

let test_backdrop () =
  check "backdrop-opacity-50";
  check "backdrop-invert"

(* The drop-shadow sizes come before the colours, and each group is ordered by
   class name. Sizes and colours both write --tw-drop-shadow, so the order
   decides the value: with the colours ahead of the sizes, drop-shadow-current
   beat drop-shadow-sm. *)
let drop_shadow_slot_order () =
  let classes =
    [
      "drop-shadow-2xl";
      "drop-shadow-lg";
      "drop-shadow-sm";
      "drop-shadow-xl";
      "drop-shadow-xs";
      "drop-shadow-current";
      "drop-shadow-indigo-500";
      "drop-shadow-inherit";
    ]
  in
  let utilities = List.map (fun c -> Result.get_ok (Tw.of_string c)) classes in
  let css =
    Cascade.Css.to_string ~minify:true (Tw.to_css ~base:false utilities)
  in
  let positions =
    List.map
      (fun c ->
        let needle = "." ^ c ^ "{" in
        let n = String.length needle and h = String.length css in
        let rec go i =
          if i + n > h then -1
          else if String.sub css i n = needle then i
          else go (i + 1)
        in
        go 0)
      classes
  in
  Alcotest.check bool "every utility is emitted" true
    (List.for_all (fun p -> p >= 0) positions);
  Alcotest.check
    (Alcotest.list Alcotest.int)
    "sizes then colours, each group by class name"
    (List.sort Int.compare positions)
    positions

(* A project-defined drop-shadow size and the built-in multi-shadow size share
   the same candidate slot. Tailwind orders both by class name, so calc comes
   before multi even though the latter has a dedicated constructor. *)
let project_drop_shadow_size_order () =
  let theme =
    Tw.Scheme.with_overrides Tw.Scheme.default
      [ ("drop-shadow-calc", "0 0 calc(1 * var(--spacing)) black") ]
  in
  let classes = [ "drop-shadow-calc"; "drop-shadow-multi" ] in
  let utilities =
    List.rev classes
    |> List.map (fun cls ->
        match Tw.of_string ~theme cls with
        | Ok utility -> utility
        | Error (`Msg message) -> Alcotest.failf "%s: %s" cls message)
  in
  let css =
    Tw.to_css ~theme ~base:false utilities |> Tw.Css.to_string ~minify:true
  in
  let position cls =
    let needle = "." ^ cls ^ "{" in
    match Astring.String.find_sub ~sub:needle css with
    | Some position -> position
    | None -> Alcotest.failf "%s missing from the tw sheet" cls
  in
  Alcotest.(check bool)
    "project size precedes multi" true
    (position "drop-shadow-calc" < position "drop-shadow-multi")

let drop_shadow_candidate_order () =
  Test_helpers.check_class_order ~test_name:"drop-shadow candidate order"
    [
      "drop-shadow-lg";
      "drop-shadow-[0_3px_1px_rgba(0,0,0,.15)]";
      "drop-shadow-2xl";
      "drop-shadow";
    ]

let suborder_matches_tailwind () =
  let open Tw in
  let shuffled =
    Test_helpers.shuffle
      [ blur_sm; blur; blur_2xl; backdrop_blur; backdrop_opacity 50. ]
  in

  Test_helpers.check_ordering_matches
    ~test_name:"filters suborder matches Tailwind" shuffled

(* A filter kind is one property slot; Tailwind orders its candidate spellings
   naturally. Per-value arithmetic reverses negative angles and the
   grayscale/invert/sepia tails, while hand-numbered blur sizes disagree with
   candidate order. *)
let candidate_order_matches_tailwind () =
  Test_helpers.check_class_order ~test_name:"filter candidate order"
    [
      "sepia-0";
      "sepia";
      "invert-65";
      "invert-0";
      "invert";
      "hue-rotate-270";
      "hue-rotate-0";
      "-hue-rotate-180";
      "-hue-rotate-90";
      "-hue-rotate-15";
      "grayscale-200";
      "grayscale-50";
      "grayscale-0";
      "grayscale";
      "blur-xs";
      "blur-xl";
      "blur-sm";
      "blur-none";
      "blur-md";
      "blur-lg";
      "blur-3xl";
      "blur-2xl";
      "blur";
      "backdrop-filter-none";
      "backdrop-filter";
      "backdrop-sepia-50";
      "backdrop-sepia-0";
      "backdrop-sepia";
      "backdrop-invert-65";
      "backdrop-invert-0";
      "backdrop-invert";
      "backdrop-hue-rotate-270";
      "backdrop-hue-rotate-0";
      "-backdrop-hue-rotate-180";
      "-backdrop-hue-rotate-90";
      "-backdrop-hue-rotate-15";
      "backdrop-grayscale-200";
      "backdrop-grayscale-50";
      "backdrop-grayscale-0";
      "backdrop-grayscale";
      "backdrop-blur-xs";
      "backdrop-blur-xl";
      "backdrop-blur-sm";
      "backdrop-blur-none";
      "backdrop-blur-md";
      "backdrop-blur-lg";
      "backdrop-blur-3xl";
      "backdrop-blur-2xl";
      "backdrop-blur";
    ]

(* backdrop-blur-N references the v4 --blur-N token, which the blur utilities
   share, and emits its --blur-N declaration. *)
let test_backdrop_blur_token () =
  let css =
    Tw.to_css [ Tw.backdrop_blur_sm ] |> Tw.Css.to_string ~minify:true
  in
  (* The whole list, which also says the utility writes the backdrop chain and
     not the plain [filter] one. *)
  Test_helpers.check_declarations "backdrop-blur-sm"
    [
      "--tw-backdrop-blur:blur(var(--blur-sm))";
      "-webkit-backdrop-filter:" ^ backdrop_chain_min;
      "backdrop-filter:" ^ backdrop_chain_min;
    ];
  (* The token's own binding is a :root declaration, left out by design. *)
  Alcotest.(check bool)
    "emits --blur-sm:8px" true
    (Astring.String.is_infix ~affix:"--blur-sm:8px" css)

(* A drop-shadow colour the theme has no token for, and a named size with an
   alpha. The size form replaces the shadow's own colour with black at that
   alpha and leaves the theme token out. *)
let test_drop_shadow_keyword_and_alpha () =
  let keyword cls colour mixed =
    Test_helpers.check_declarations cls
      [
        "--tw-drop-shadow-color:" ^ colour;
        "--tw-drop-shadow-color:color-mix(in oklab," ^ mixed
        ^ " var(--tw-drop-shadow-alpha),transparent)";
        "--tw-drop-shadow:var(--tw-drop-shadow-size)";
      ]
  in
  keyword "drop-shadow-current" "currentcolor" "currentcolor";
  keyword "drop-shadow-transparent" "transparent" "transparent";
  (* The whole list says the size form replaces the shadow's own colour and
     leaves the theme token out. *)
  Test_helpers.check_declarations "drop-shadow-xl/25"
    [
      "--tw-drop-shadow-alpha:25%";
      "--tw-drop-shadow-size:drop-shadow(0 9px 7px \
       var(--tw-drop-shadow-color,oklab(0%0 0/.25)))";
      "--tw-drop-shadow:var(--tw-drop-shadow-size)";
      chain_min;
    ]

(* Arbitrary filter arguments are safe token streams; the browser, rather than
   the generator, applies the function's value grammar. *)
let test_arbitrary_amount_token_streams () =
  check "brightness-[abc]";
  check "invert-[xyz]";
  check "backdrop-sepia-[nope]";
  check "drop-shadow-[<value>]";
  check "brightness-[1.5]";
  check "saturate-[150%]";
  check "brightness-[var(--x)]"

(* An unterminated comment is complete at the end of an arbitrary value. When
   the value is embedded in a filter function, the generated closing parenthesis
   must remain outside that comment. *)
let test_arbitrary_amount_unterminated_comment () =
  Test_helpers.check_declarations "backdrop-brightness-[1px/*x]"
    [
      "--tw-backdrop-brightness:brightness(1px)";
      "-webkit-backdrop-filter:" ^ backdrop_chain_min;
      "backdrop-filter:" ^ backdrop_chain_min;
    ]

(* An arbitrary filter spells its spaces with [_], so a multi-function chain
   like filter-[blur(4px)_saturate(150%)] has to be decoded before it is
   parsed. *)
let test_arbitrary_filter_chain () =
  (* An arbitrary filter replaces the chain rather than joining it, so the whole
     list is one declaration - two for backdrop, which aliases its property for
     WebKit. *)
  let filters cls value =
    Test_helpers.check_declarations ~minify:false cls [ "filter: " ^ value ]
  in
  let backdrop_filters cls value =
    Test_helpers.check_declarations ~minify:false cls
      [ "-webkit-backdrop-filter: " ^ value; "backdrop-filter: " ^ value ]
  in
  filters "filter-[blur(4px)_saturate(150%)]" "blur(4px) saturate(150%)";
  backdrop_filters "backdrop-filter-[blur(4px)_saturate(150%)]"
    "blur(4px) saturate(150%)";
  (* single-function and var() forms *)
  filters "filter-[blur(4px)]" "blur(4px)";
  filters "filter-[var(--my-filter)]" "var(--my-filter)";
  backdrop_filters "backdrop-filter-[blur(4px)]" "blur(4px)";
  backdrop_filters "backdrop-filter-[var(--x)]" "var(--x)"

(* A bracket value the filter grammar cannot take is not a utility, and neither
   is a drop-shadow name the theme has no --drop-shadow-<name> token for. *)
let test_unparseable_arbitrary_filter_rejected () =
  let rejected =
    Test_helpers.check_invalid_class ~why:Test_helpers.Not_a_utility
  in
  (* A bracket the filter grammar declines names the family's own longhand, so
     it reaches the sheet as the token stream it is. A drop-shadow *name* the
     theme has no token for is a different thing: it names no value at all, so
     it stays refused, as it is upstream. *)
  Test_helpers.check_declarations ~minify:false "filter-[nope(1)]"
    [ "filter: nope(1)" ];
  Test_helpers.check_declarations ~minify:false "backdrop-filter-[nope(1)]"
    [ "-webkit-backdrop-filter: nope(1)"; "backdrop-filter: nope(1)" ];
  rejected "drop-shadow-nope";
  check "filter-[blur(4px)]";
  check "backdrop-filter-[blur(4px)]";
  check "drop-shadow-xs";
  check "drop-shadow-red-500"

(* Every filter class the parser accepts renders at least one declaration; an
   accepted class that emits nothing is the silent-acceptance bug. *)
let test_no_empty_rules () =
  (* A search for ":" anywhere in the sheet is satisfied by the @layer line, so
     this said nothing at all. The declaration list is the assertion. *)
  let non_empty cls =
    match Test_helpers.declarations_of_class cls with
    | [] -> Alcotest.failf "%s emits no declaration" cls
    | _ :: _ -> ()
  in
  non_empty "filter-[blur(4px)]";
  non_empty "backdrop-filter-[blur(4px)]";
  non_empty "drop-shadow-[0_0_2px_red]";
  non_empty "drop-shadow-xl/25"

(* Filters are the case the text-level comparison cannot judge: a drop-shadow
   colour and a drop-shadow size meet in --tw-drop-shadow-size, so what an
   element ends up filtering by is only visible once rendered. *)
let rendering_matches_tailwind () =
  let classes =
    [
      "blur-sm";
      "blur";
      "brightness-125";
      "contrast-75";
      "grayscale";
      "invert";
      "saturate-150";
      "sepia";
      "drop-shadow-sm";
      "drop-shadow-xl";
      "drop-shadow-current";
      "drop-shadow-indigo-500";
      "backdrop-blur";
      "backdrop-opacity-50";
    ]
  in
  Test_helpers.check_rendering_matches ~test_name:"filters render like Tailwind"
    (List.map (fun c -> Result.get_ok (Tw.of_string c)) classes)

(* An arbitrary angle is spelled in the class name the way the author wrote it.
   Rendering it back from the parsed angle left the trailing dot of an integral
   float on every unit but [deg], so the selector could not match the markup. *)
let test_arbitrary_angle_class_name () =
  List.iter check
    [
      "hue-rotate-[2rad]";
      "hue-rotate-[1turn]";
      "hue-rotate-[100grad]";
      "hue-rotate-[45deg]";
      "hue-rotate-[0.5rad]";
      "-hue-rotate-[2rad]";
      "backdrop-hue-rotate-[2rad]";
      "-backdrop-hue-rotate-[1turn]";
    ]

(* The arbitrary hue-rotate argument is forwarded even when it is not a typed
   angle. *)
let test_arbitrary_angle_token_streams () =
  List.iter check
    [
      "hue-rotate-[2]";
      "hue-rotate-[2zz]";
      "hue-rotate-[deg]";
      "backdrop-hue-rotate-[2px]";
    ]

(* [blur-[...]] takes a length, read with cascade's grammar, so [calc()] and
   every unit work. A bracket the length grammar cannot read is forwarded as a
   token stream, and [to_css] never raises on it. *)
let test_arbitrary_blur_token_streams () =
  let renders cls =
    match Tw.of_string cls with
    | Ok u -> ignore (Tw.to_css ~base:false [ u ] |> Tw.Css.to_string)
    | Error (`Msg m) -> Alcotest.failf "%s: %s" cls m
  in
  renders "blur-[foo]";
  renders "blur-[red]";
  renders "blur-[1]";
  renders "backdrop-blur-[foo]";
  renders "backdrop-blur-[a,b]";
  renders "blur-[4px]";
  renders "blur-[.5rem]";
  renders "blur-[calc(1px_+_2px)]";
  renders "blur-[1vw]";
  renders "blur-[var(--x)]";
  (* A sizing keyword is not a [blur()] argument, but Tailwind writes it through
     and so do we; rejecting it would drop CSS Tailwind emits. *)
  renders "blur-[none]";
  renders "backdrop-blur-[4px]";
  renders "backdrop-blur-[calc(1px_+_2px)]"

(* A [--blur-*] token the project declared in its [@theme] names a radius the
   built-in scale has no slot for. Tailwind generates the utility from it,
   filter chain included. *)
let test_project_blur_token () =
  let entry = Test_helpers.theme_entry "--blur-soft: 7px;" in
  let theme = Tw_tools.Entry_theme.of_css entry in
  (* Channel then chain: "filter chain included" is what this test is for. *)
  Test_helpers.check_declarations ~theme ~minify:false "blur-soft"
    [ "--tw-blur: blur(var(--blur-soft))"; chain ];
  Test_helpers.check_invalid_class ~why:Test_helpers.Not_a_utility ~entry
    "blur-nope"

(* Tailwind reads a [backdrop-blur-<name>] radius from [--backdrop-blur-<name>],
   then from [--blur-<name>] (themeKeys [--backdrop-blur], [--blur]); a plain
   [blur-<name>] reads [--blur-<name>] only. *)
let test_project_backdrop_blur_token () =
  let entry =
    Test_helpers.theme_entry "--blur-soft: 3px; --backdrop-blur-hard: 9px;"
  in
  let theme = Tw_tools.Entry_theme.of_css entry in
  Test_helpers.check_declarations ~theme "backdrop-blur-soft"
    [
      "--tw-backdrop-blur:blur(var(--blur-soft))";
      "-webkit-backdrop-filter:" ^ backdrop_chain_min;
      "backdrop-filter:" ^ backdrop_chain_min;
    ];
  Test_helpers.check_declarations ~theme "backdrop-blur-hard"
    [
      "--tw-backdrop-blur:blur(var(--backdrop-blur-hard))";
      "-webkit-backdrop-filter:" ^ backdrop_chain_min;
      "backdrop-filter:" ^ backdrop_chain_min;
    ];
  Test_helpers.check_invalid_class ~why:Test_helpers.Not_a_utility ~entry
    "blur-hard"

(* The same themeKeys hold for a built-in size: a project [--backdrop-blur-sm]
   is the radius [backdrop-blur-sm] reads, and [blur-sm] keeps [--blur-sm]. *)
let test_project_backdrop_blur_size_token () =
  let entry = Test_helpers.theme_entry "--backdrop-blur-sm: 5px;" in
  let theme = Tw_tools.Entry_theme.of_css entry in
  Test_helpers.check_declarations ~theme "backdrop-blur-sm"
    [
      "--tw-backdrop-blur:blur(var(--backdrop-blur-sm))";
      "-webkit-backdrop-filter:" ^ backdrop_chain_min;
      "backdrop-filter:" ^ backdrop_chain_min;
    ];
  Test_helpers.check_declarations ~theme "blur-sm"
    [ "--tw-blur:blur(var(--blur-sm))"; chain_min ]

(* An arbitrary drop shadow takes a [/opacity], as a named size does: the
   modifier's alpha replaces every layer's, as Tailwind's relative [oklab()]
   does, folded at build time for a colour with sRGB bytes; a [var()] keeps its
   spelling in the fallback and takes the relative form behind a guard, and
   [currentcolor] a [color-mix()] behind its own. A trailing [var()] is the
   colour, as Tailwind reads it, not another length. *)
let test_drop_shadow_arbitrary_opacity () =
  Test_helpers.check_declarations "drop-shadow-[0_1px_2px_#0000001a]/50"
    [
      "--tw-drop-shadow-alpha:50%";
      "--tw-drop-shadow-size:drop-shadow(0 1px 2px \
       var(--tw-drop-shadow-color,oklab(0%0 0/.5)))";
      "--tw-drop-shadow:var(--tw-drop-shadow-size)";
      chain_min;
    ];
  Test_helpers.check_declarations "drop-shadow-[0_1px_2px_var(--c)]/50"
    [
      "--tw-drop-shadow-alpha:50%";
      "--tw-drop-shadow-size:drop-shadow(0 1px 2px \
       var(--tw-drop-shadow-color,var(--c)))";
      "--tw-drop-shadow-size:drop-shadow(0 1px 2px \
       var(--tw-drop-shadow-color,oklab(from var(--c) l a b/50%)))";
      "--tw-drop-shadow:var(--tw-drop-shadow-size)";
      chain_min;
    ];
  Test_helpers.check_declarations "drop-shadow-[0_1px_2px_currentcolor]/50"
    [
      "--tw-drop-shadow-alpha:50%";
      "--tw-drop-shadow-size:drop-shadow(0 1px 2px \
       var(--tw-drop-shadow-color,currentcolor))";
      "--tw-drop-shadow-size:drop-shadow(0 1px 2px \
       var(--tw-drop-shadow-color,color-mix(in oklab,currentcolor \
       50%,transparent)))";
      "--tw-drop-shadow:var(--tw-drop-shadow-size)";
      chain_min;
    ];
  Test_helpers.check_declarations "drop-shadow-[0_1px_2px_var(--c)]"
    [
      "--tw-drop-shadow-size:drop-shadow(0 1px 2px \
       var(--tw-drop-shadow-color,var(--c)))";
      "--tw-drop-shadow:var(--tw-drop-shadow-size)";
      chain_min;
    ]

(* A project [--drop-shadow-<name>] takes a modifier the way the scale does, and
   a trailing [var()] in its value is the colour, not a spread. *)
let test_project_drop_shadow_opacity () =
  let theme =
    Tw.Scheme.with_overrides Tw.Scheme.default
      [ ("drop-shadow-halo", "0 0 4px var(--halo)") ]
  in
  Test_helpers.check_declarations ~theme "drop-shadow-halo"
    [
      "--tw-drop-shadow-size:drop-shadow(0 0 4px \
       var(--tw-drop-shadow-color,var(--halo)))";
      "--tw-drop-shadow:drop-shadow(var(--drop-shadow-halo))";
      chain_min;
    ];
  Test_helpers.check_declarations ~theme "drop-shadow-halo/50"
    [
      "--tw-drop-shadow-alpha:50%";
      "--tw-drop-shadow-size:drop-shadow(0 0 4px \
       var(--tw-drop-shadow-color,var(--halo)))";
      "--tw-drop-shadow-size:drop-shadow(0 0 4px \
       var(--tw-drop-shadow-color,oklab(from var(--halo) l a b/50%)))";
      "--tw-drop-shadow:var(--tw-drop-shadow-size)";
      chain_min;
    ]

(* A sized drop shadow reads a project override of its token into
   [--tw-drop-shadow-size] as well, in the modifier form too. A bracket alpha
   with no [%] is the author's own number, and an alpha read from a custom
   property puts the default stack's colours behind the guard. *)
let test_drop_shadow_size_reads_the_theme () =
  let theme =
    Tw.Scheme.with_overrides Tw.Scheme.default
      [ ("drop-shadow-sm", "0 1px 1px red") ]
  in
  Test_helpers.check_declarations ~theme "drop-shadow-sm"
    [
      "--tw-drop-shadow-size:drop-shadow(0 1px 1px \
       var(--tw-drop-shadow-color,red))";
      "--tw-drop-shadow:drop-shadow(var(--drop-shadow-sm))";
      chain_min;
    ];
  Test_helpers.check_declarations ~theme "drop-shadow-sm/50"
    [
      "--tw-drop-shadow-alpha:50%";
      "--tw-drop-shadow-size:drop-shadow(0 1px 1px \
       var(--tw-drop-shadow-color,oklab(62.79553606%.22486306 .1258463/.5)))";
      "--tw-drop-shadow:var(--tw-drop-shadow-size)";
      chain_min;
    ];
  Test_helpers.check_declarations "drop-shadow-xl/[25]"
    [
      "--tw-drop-shadow-alpha:25";
      "--tw-drop-shadow-size:drop-shadow(0 9px 7px \
       var(--tw-drop-shadow-color,oklab(0%0 0/25)))";
      "--tw-drop-shadow:var(--tw-drop-shadow-size)";
      chain_min;
    ];
  Test_helpers.check_declarations "drop-shadow/[var(--o)]"
    [
      "--tw-drop-shadow-alpha:var(--o)";
      "--tw-drop-shadow-size:drop-shadow(0 1px 2px \
       var(--tw-drop-shadow-color,#0000001a))drop-shadow(0 1px 1px \
       var(--tw-drop-shadow-color,#0000000f))";
      "--tw-drop-shadow-size:drop-shadow(0 1px 2px \
       var(--tw-drop-shadow-color,oklab(from #0000001a l a \
       b/var(--o))))drop-shadow(0 1px 1px \
       var(--tw-drop-shadow-color,oklab(from #0000000f l a b/var(--o))))";
      "--tw-drop-shadow:drop-shadow(0 1px 2px #0000001a)drop-shadow(0 1px 1px \
       #0000000f)";
      chain_min;
    ]

(* A drop shadow read whole from a custom property takes a modifier: the alpha
   channel is set and the value kept, as Tailwind writes it. *)
let test_var_drop_shadow_takes_a_modifier () =
  Test_helpers.check_declarations "drop-shadow-[var(--s)]/50"
    [
      "--tw-drop-shadow-alpha:50%";
      "--tw-drop-shadow-size:drop-shadow(var(--s))";
      "--tw-drop-shadow:var(--tw-drop-shadow-size)";
      chain_min;
    ]

(* A bracket that reads as a colour, or carries a [color:] hint, is the drop
   shadow's colour, the way [shadow-[...]] reads its bracket: Tailwind sets
   [--tw-drop-shadow-color], mixes the alpha channel into it behind the guard
   and points [--tw-drop-shadow] at the size. Such a bracket takes a modifier
   and an [--alpha()] call. A bare [var()] stays the size: nothing says what the
   property holds.

   A hex under a literal alpha folds the byte into the plain fallback, as the
   box shadow's channel does, where the CLI writes an sRGB mix; the canonical
   differ reads the two as one colour. *)
let test_drop_shadow_bracket_colour () =
  let colour cls fallback mixed =
    Test_helpers.check_declarations ~minify:false cls
      [
        "--tw-drop-shadow-color: " ^ fallback;
        "--tw-drop-shadow-color: color-mix(in oklab, " ^ mixed
        ^ " var(--tw-drop-shadow-alpha), transparent)";
        "--tw-drop-shadow: var(--tw-drop-shadow-size)";
      ]
  in
  colour "drop-shadow-[#123456]" "#123456" "#123456";
  colour "drop-shadow-[red]" "red" "red";
  colour "drop-shadow-[color:red]" "red" "red";
  colour "drop-shadow-[color:var(--c)]" "var(--c)" "var(--c)";
  colour "drop-shadow-(color:--c)" "var(--c)" "var(--c)";
  colour "drop-shadow-[red]/50" "color-mix(in srgb, red 50%, transparent)"
    "color-mix(in oklab, red 50%, transparent)";
  colour "drop-shadow-[color:var(--c)]/50" "var(--c)"
    "color-mix(in oklab, var(--c) 50%, transparent)";
  colour "drop-shadow-[color:var(--c)]/(--o)" "var(--c)"
    "color-mix(in oklab, var(--c) var(--o), transparent)";
  colour "drop-shadow-[#123456]/(--o)" "#123456"
    "color-mix(in oklab, #123456 var(--o), transparent)";
  colour "drop-shadow-[--alpha(red/50%)]"
    "color-mix(in oklab, red 50%, transparent)"
    "color-mix(in oklab, red 50%, transparent)";
  colour "drop-shadow-[#123456]/50" "#12345680"
    "oklab(31.91684206% -.02338737 -.06857615 / .5)";
  let theme =
    Tw.Scheme.with_overrides Tw.Scheme.default [ ("opacity-half", "50%") ]
  in
  Test_helpers.check_declarations ~theme ~minify:false "drop-shadow-[red]/half"
    [
      "--tw-drop-shadow-color: color-mix(in srgb, red 50%, transparent)";
      "--tw-drop-shadow-color: color-mix(in oklab, color-mix(in oklab, red \
       var(--opacity-half), transparent) var(--tw-drop-shadow-alpha), \
       transparent)";
      "--tw-drop-shadow: var(--tw-drop-shadow-size)";
    ];
  (* the size a bare [var()] names, with and without the alpha channel *)
  Test_helpers.check_declarations ~minify:false "drop-shadow-[var(--c)]"
    [
      "--tw-drop-shadow-size: drop-shadow(var(--c))";
      "--tw-drop-shadow: var(--tw-drop-shadow-size)";
      chain;
    ];
  Test_helpers.check_declarations ~minify:false "drop-shadow-[var(--c)]/(--o)"
    [
      "--tw-drop-shadow-alpha: var(--o)";
      "--tw-drop-shadow-size: drop-shadow(var(--c))";
      "--tw-drop-shadow: var(--tw-drop-shadow-size)";
      chain;
    ];
  List.iter check
    [
      "drop-shadow-[#123456]";
      "drop-shadow-[#123456]/50";
      "drop-shadow-[color:var(--c)]/(--o)";
      "drop-shadow-[--alpha(red/50%)]";
      "drop-shadow-[red]/50";
    ]

(* A named [--opacity-*] token on a drop-shadow size is refused: Tailwind reads
   no alpha off it there and compiles nothing, where a number, a bracket or a
   custom property sets the alpha channel. The bare [drop-shadow/half] is the
   one form Tailwind keeps, and it writes it as if no modifier were given. *)
let test_drop_shadow_named_alpha_on_size () =
  let theme =
    Tw.Scheme.with_overrides Tw.Scheme.default
      [ ("opacity-half", "50%"); ("drop-shadow-halo", "0 0 4px red") ]
  in
  List.iter
    (fun cls ->
      match Tw.of_string ~theme cls with
      | Error _ -> ()
      | Ok u -> Alcotest.failf "%s parsed as %s" cls (Tw.pp u))
    [
      "drop-shadow-lg/half";
      "drop-shadow-[var(--c)]/half";
      "drop-shadow-[0_0_1px_red]/half";
      "drop-shadow-halo/half";
    ];
  Test_helpers.check_declarations ~theme ~minify:false "drop-shadow/half"
    [
      "--tw-drop-shadow-size: drop-shadow(0 1px 2px \
       var(--tw-drop-shadow-color, #0000001a)) drop-shadow(0 1px 1px \
       var(--tw-drop-shadow-color, #0000000f))";
      "--tw-drop-shadow: drop-shadow(0 1px 2px #0000001a) drop-shadow(0 1px \
       1px #0000000f)";
      chain;
    ];
  Test_helpers.check_declarations ~theme ~minify:false "drop-shadow-md/50"
    [
      "--tw-drop-shadow-alpha: 50%";
      "--tw-drop-shadow-size: drop-shadow(0 3px 3px \
       var(--tw-drop-shadow-color, oklab(0% 0 0 / .5)))";
      "--tw-drop-shadow: var(--tw-drop-shadow-size)";
      chain;
    ]

(* A data-type hint chooses the longhand and is no part of the value, so a hint
   the family does not know still leaves only what follows it in the sheet. *)
let test_unknown_hint_is_not_the_value () =
  List.iter Test_helpers.check_class_matches_tailwind
    [
      "brightness-[foo:2]";
      "contrast-[foo:150%]";
      "grayscale-[foo:50%]";
      "invert-[foo:0.5]";
      "saturate-[foo:2]";
      "sepia-[foo:var(--x)]";
      "backdrop-brightness-[foo:2]";
      "backdrop-contrast-[foo:2]";
      "backdrop-grayscale-[foo:50%]";
      "backdrop-invert-[foo:0.5]";
      "backdrop-saturate-[foo:2]";
      "backdrop-sepia-[foo:50%]";
      "backdrop-opacity-[foo:0.5]";
    ]

(* A shadow no reader takes, which is any value after a hint the family does not
   know, still has its colour routed through the colour channel, the way
   Tailwind picks that colour out of the tokens. *)
let test_unread_drop_shadow_colour () =
  List.iter Test_helpers.check_class_matches_tailwind
    [
      "drop-shadow-[foo:red]";
      "drop-shadow-[foo:0_0_2px_red]";
      "drop-shadow-[red_foo]";
    ]

(* A negated bracket the angle reader cannot read is [calc(<value> * -1)], with
   the value after any hint, as Tailwind writes it. *)
let test_negated_token_stream () =
  List.iter Test_helpers.check_class_matches_tailwind
    [
      "-hue-rotate-[foo]";
      "-hue-rotate-[3px]";
      "-hue-rotate-[foo:45deg]";
      "-backdrop-hue-rotate-[foo:45deg]";
      "-backdrop-hue-rotate-[url(x.png)_center]";
    ]

(* A bracket that opens with a var() and goes on past it is no custom property
   reference: Tailwind writes it as it stands. *)
let test_var_prefixed_bracket () =
  List.iter Test_helpers.check_class_matches_tailwind
    [
      "blur-[var(--a)_1px]";
      "blur-[var(--a),foo]";
      "brightness-[var(--a)_1px]";
      "brightness-[var(--a),foo]";
      "contrast-[var(--a)_1px]";
      "contrast-[var(--a),foo]";
      "grayscale-[var(--a)_1px]";
      "grayscale-[var(--a),foo]";
      "invert-[var(--a)_1px]";
      "invert-[var(--a),foo]";
      "saturate-[var(--a)_1px]";
      "saturate-[var(--a),foo]";
      "sepia-[var(--a)_1px]";
      "sepia-[var(--a),foo]";
      "backdrop-blur-[var(--a)_1px]";
      "backdrop-blur-[var(--a),foo]";
      "backdrop-brightness-[var(--a)_1px]";
      "backdrop-brightness-[var(--a),foo]";
      "backdrop-opacity-[var(--a)_1px]";
      "backdrop-opacity-[var(--a),foo]";
    ]

(* With no [--blur-none] token, [blur-none] empties the radius and writes the
   whole filter chain, so Tailwind registers every channel of that chain with
   [@property] and initialises it in the properties layer, as it does for
   [backdrop-blur-none]. *)
let test_blur_none_registers_chain () =
  List.iter Test_helpers.check_class_matches_tailwind
    [ "blur-none"; "backdrop-blur-none" ]

let tests =
  [
    Alcotest.test_case "var-prefixed bracket" `Quick test_var_prefixed_bracket;
    test_case "negated token stream" `Quick test_negated_token_stream;
    test_case "drop-shadow arbitrary opacity" `Quick
      test_drop_shadow_arbitrary_opacity;
    test_case "drop-shadow bracket colour" `Quick
      test_drop_shadow_bracket_colour;
    test_case "drop-shadow named alpha on a size" `Quick
      test_drop_shadow_named_alpha_on_size;
    test_case "project drop-shadow opacity" `Quick
      test_project_drop_shadow_opacity;
    test_case "drop-shadow size reads the theme" `Quick
      test_drop_shadow_size_reads_the_theme;
    test_case "var drop-shadow takes a modifier" `Quick
      test_var_drop_shadow_takes_a_modifier;
    test_case "arbitrary angle class name" `Quick
      test_arbitrary_angle_class_name;
    test_case "arbitrary angle token streams" `Quick
      test_arbitrary_angle_token_streams;
    test_case "arbitrary blur token streams" `Quick
      test_arbitrary_blur_token_streams;
    test_case "drop-shadow keyword color and alpha" `Quick
      test_drop_shadow_keyword_and_alpha;
    test_case "filters render like Tailwind" `Slow rendering_matches_tailwind;
    test_case "blur" `Quick test_blur;
    test_case "arbitrary amount token streams" `Quick
      test_arbitrary_amount_token_streams;
    test_case "arbitrary amount unterminated comment" `Quick
      test_arbitrary_amount_unterminated_comment;
    test_case "arbitrary filter chain" `Quick test_arbitrary_filter_chain;
    test_case "unparseable arbitrary filter rejected" `Quick
      test_unparseable_arbitrary_filter_rejected;
    test_case "accepted filters emit declarations" `Quick test_no_empty_rules;
    test_case "drop-shadow-xs (v4.3.1 size)" `Quick test_drop_shadow_xs;
    test_case "drop-shadow color (default theme)" `Quick test_drop_shadow_color;
    test_case "drop-shadow opacity keeps both layers" `Quick
      test_drop_shadow_opacity_keeps_both_layers;
    test_case "drop-shadow fractional alpha" `Quick
      test_drop_shadow_fractional_alpha;
    test_case "backdrop" `Quick test_backdrop;
    test_case "backdrop-blur token" `Quick test_backdrop_blur_token;
    test_case "filters suborder matches Tailwind" `Quick
      suborder_matches_tailwind;
    test_case "filter candidate order" `Slow candidate_order_matches_tailwind;
    test_case "drop-shadow slot order" `Quick drop_shadow_slot_order;
    test_case "project drop-shadow size order" `Quick
      project_drop_shadow_size_order;
    test_case "drop-shadow candidate order" `Slow drop_shadow_candidate_order;
    test_case "project blur token" `Quick test_project_blur_token;
    test_case "project backdrop-blur token" `Quick
      test_project_backdrop_blur_token;
    test_case "project backdrop-blur size token" `Quick
      test_project_backdrop_blur_size_token;
    test_case "unknown hint is not the value" `Quick
      test_unknown_hint_is_not_the_value;
    test_case "unread drop shadow colour" `Quick test_unread_drop_shadow_colour;
    test_case "blur-none registers the chain" `Quick
      test_blur_none_registers_chain;
  ]

let suite = ("filters", tests)
