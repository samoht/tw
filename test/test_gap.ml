module Css = Cascade.Css
open Alcotest
open Test_helpers

let check = check_handler_roundtrip (module Tw.Gap.Handler)

let of_string_valid () =
  (* Gap all *)
  check "gap-0";
  check "gap-1";
  check "gap-4";
  check "gap-px";
  check "gap-0.5";
  check "gap-1.5";

  (* Gap x *)
  check "gap-x-0";
  check "gap-x-2";
  check "gap-x-4";
  check "gap-x-px";

  (* Gap y *)
  check "gap-y-0";
  check "gap-y-2";
  check "gap-y-6";
  check "gap-y-px";

  (* Space utilities *)
  check "space-x-2";
  check "space-y-4";
  check "-space-x-1";
  check "-space-y-2";
  (* px-valued space, both signs *)
  check "space-x-px";
  check "space-y-px";
  check "-space-x-px";
  check "-space-y-px"

let of_string_invalid () =
  let fail_maybe = Test_helpers.check_invalid_parts (module Tw.Gap.Handler) in

  fail_maybe [ "gap" ];
  fail_maybe [ "gap"; "invalid" ];
  fail_maybe [ "gap"; "x" ];
  fail_maybe [ "gap"; "y" ];
  fail_maybe [ "space" ];
  fail_maybe [ "space"; "x" ];
  fail_maybe []

let suborder_matches_tailwind () =
  let open Tw in
  let utilities =
    List.concat_map
      (fun n -> [ gap n; gap_x n; gap_y n ])
      Test_helpers.spacing_values
  in
  let shuffled = Test_helpers.shuffle utilities in

  Test_helpers.check_ordering_matches ~test_name:"gap suborder matches Tailwind"
    shuffled

let require_parse class_name =
  match Tw.of_string class_name with
  | Ok u -> u
  | Error (`Msg m) -> Alcotest.failf "%s: %s" class_name m

(* gap and space interleave in Tailwind's property-registration order: .gap-4
   comes before :where(.space-x-2 > :not(:last-child)). *)
let mixed_gap_space_order_matches_tailwind () =
  [ "gap-4"; "space-x-2" ] |> List.map require_parse
  |> Test_helpers.check_ordering_matches
       ~test_name:"mixed gap/space order matches Tailwind"

(* gap-x (column-gap) sorts before gap-y (row-gap) regardless of arbitrary vs
   standard values. *)
let mixed_gap_axis_arbitrary_order_matches_tailwind () =
  [ "gap-4"; "gap-x-[4px]"; "gap-y-1.5" ]
  |> List.map require_parse
  |> Test_helpers.check_ordering_matches
       ~test_name:"mixed gap axis arbitrary order matches Tailwind"

(* space-x-px / -space-x-px use a literal +/-1px gap (no --spacing multiple),
   wrapped in the reverse calc like the numeric variants. *)
let test_space_px_values () =
  (* The whole list, which is where "sets no --spacing" is said, and the px step
     writes both margins. *)
  let px_step cls step =
    Test_helpers.check_declarations ~minify:false cls
      [
        "--tw-space-x-reverse: 0";
        "margin-inline-start: calc(" ^ step ^ " * var(--tw-space-x-reverse))";
        "margin-inline-end: calc(" ^ step
        ^ " * calc(1 - var(--tw-space-x-reverse)))";
      ]
  in
  px_step "space-x-px" "1px";
  px_step "-space-x-px" "-1px"

(* Each step multiplies the spacing scale by its own number: gap-64 is
   calc(var(--spacing)*64). *)
let test_css_values () =
  Test_helpers.check_declarations "gap-64" [ "gap:calc(var(--spacing)*64)" ];
  Test_helpers.check_declarations "gap-4" [ "gap:calc(var(--spacing)*4)" ];
  Test_helpers.check_declarations "gap-x-10"
    [ "column-gap:calc(var(--spacing)*10)" ]

(* Arbitrary gaps accept the full length grammar (container-query units, calc,
   and the CSS-wide keywords), not just px/rem, and round-trip verbatim. *)
let test_arbitrary_length_grammar () =
  Test_helpers.check_declarations "gap-[5cqw]" [ "gap:5cqw" ];
  Test_helpers.check_declarations "gap-[calc(1rem/16*7)]"
    [ "gap:calc(1rem/16*7)" ];
  Test_helpers.check_declarations "gap-[inherit]" [ "gap:inherit" ];
  check "gap-[5cqw]";
  check "gap-[inherit]";
  check "gap-[4px]"

(* An arbitrary value is read by the whole decoder, not by its last stage alone:
   [_] is a space, [--spacing(n)] expands to the spacing product, and only then
   are the math operators re-spaced. Tailwind emits all of these. *)
let test_arbitrary_value_decoder_stages () =
  Test_helpers.check_declarations "gap-[calc(1px_+_1px)]"
    [ "gap:calc(1px + 1px)" ];
  Test_helpers.check_declarations "gap-x-[calc(1px_+_1px)]"
    [ "column-gap:calc(1px + 1px)" ];
  Test_helpers.check_declarations "gap-y-[calc(1px_+_1px)]"
    [ "row-gap:calc(1px + 1px)" ];
  Test_helpers.check_declarations "gap-[--spacing(4)]"
    [ "gap:calc(var(--spacing)*4)" ]

(* The paren shorthand is Tailwind's first candidate value and literal px its
   last; numeric and bracket values stay between those boundaries. *)
let test_gap_candidate_boundaries () =
  Test_helpers.check_class_order ~test_name:"gap candidate boundaries"
    [ "space-y-2"; "gap-px"; "gap-[5cqw]"; "gap-10"; "gap-(--gap)"; "gap-1.5" ]

(* gap'/gap_x'/gap_y' take a half-step float; space_x/space_y take an int and
   have a [']-suffixed float sibling, same convention as [p]/[p']. *)
let typed_prime () =
  let open Tw in
  check_typed_class "gap-0.5" (gap' 0.5);
  check_typed_class "gap-x-1.5" (gap_x' 1.5);
  check_typed_class "gap-y-0.5" (gap_y' 0.5);
  check_typed_class "gap-4" (gap 4);
  check_typed_class "space-x-2" (space_x 2);
  check_typed_class "space-x-2.5" (space_x' 2.5);
  check_typed_class "space-y-4" (space_y 4);
  check_typed_class "space-y-0.5" (space_y' 0.5)

(* A data-type hint chooses the longhand and says nothing about the value. Gap
   writes one longhand per axis, so every hint reaches it and the length reader
   sees only what follows the hint, which stays in the class name. *)
let test_data_type_hint_before_the_length_reader () =
  check_declarations "gap-[length:4px]" [ "gap:4px" ];
  check_declarations "gap-x-[foo:4px]" [ "column-gap:4px" ];
  check_declarations "gap-[length:var(--x)]" [ "gap:var(--x)" ];
  List.iter check
    [ "gap-[length:4px]"; "gap-x-[foo:4px]"; "gap-[length:var(--x)]" ];
  let reject c = check_invalid_input (module Tw.Gap.Handler) c in
  reject "gap-[:4px]";
  reject "gap-[length:]"

(* Gap has no negative form in Tailwind either, and the class printer writes the
   absolute value, so [gap (-2)] came back as [gap-2]. It is refused at
   construction, as a negative padding is. *)
let typed_negative () =
  let open Tw in
  check_raises "gap (-2) is refused"
    (Invalid_argument "gap: gap has no negative size, got -2") (fun () ->
      ignore (gap (-2)));
  check_raises "gap_x' (-0.5) is refused"
    (Invalid_argument "gap_x': gap has no negative size, got -0.5") (fun () ->
      ignore (gap_x' (-0.5)));
  check_typed_class "gap-0" (gap 0)

(* A [space-*] bracket holding a length or a [var()] takes either sign, with the
   value after any hint, as Tailwind writes it. *)
let test_space_bracket_lengths () =
  List.iter Test_helpers.check_class_matches_tailwind
    [
      "space-x-[var(--x)]";
      "space-y-[foo:var(--x)]";
      "-space-x-[3px]";
      "-space-y-[50%]";
      "-space-x-[var(--x)]";
      "-space-y-[foo:3px]";
    ]

(* Tailwind's space-x and space-y write 0 for both margins when the step is
   zero: [--spacing(0)], [--spacing(-0)], or a bracket that reads as a unitless
   or length zero. A percentage or a calc() keeps the reverse calc. The calc is
   not 0 in general: --tw-space-y-reverse is syntax "*", so [1 + 2px] makes
   [calc(0px * var(--tw-space-y-reverse))] 2px. *)
let test_space_zero_step () =
  let zero cls start end_ reverse =
    Test_helpers.check_declarations ~minify:false cls
      [ reverse ^ ": 0"; start ^ ": 0"; end_ ^ ": 0" ]
  in
  let x cls =
    zero cls "margin-inline-start" "margin-inline-end" "--tw-space-x-reverse"
  in
  let y cls =
    zero cls "margin-block-start" "margin-block-end" "--tw-space-y-reverse"
  in
  x "space-x-0";
  x "-space-x-0";
  y "space-y-0";
  y "-space-y-0";
  y "space-y-[0]";
  y "space-y-[0px]";
  y "space-y-[0rem]";
  List.iter Test_helpers.check_class_matches_tailwind
    [
      "space-x-0";
      "-space-y-0";
      "space-y-[0]";
      "-space-x-[0em]";
      "space-y-[0%]";
      "space-y-[calc(0px)]";
    ]

(* A bracket that opens with a var() and goes on past it is no custom property
   reference: Tailwind writes it as it stands. *)
let test_var_prefixed_bracket () =
  List.iter Test_helpers.check_class_matches_tailwind
    [
      "gap-[var(--a)_1px]";
      "gap-[var(--a),foo]";
      "gap-x-[var(--a)_1px]";
      "gap-x-[var(--a),foo]";
    ]

let tests =
  [
    Alcotest.test_case "var-prefixed bracket" `Quick test_var_prefixed_bracket;
    test_case "space bracket lengths" `Quick test_space_bracket_lengths;
    test_case "space zero step" `Quick test_space_zero_step;
    test_case "typed constructors: negative size" `Quick typed_negative;
    test_case "data-type hint before the length reader" `Quick
      test_data_type_hint_before_the_length_reader;
    test_case "gap of_string - valid values" `Quick of_string_valid;
    test_case "typed constructors: half-step" `Quick typed_prime;
    test_case "gap of_string - invalid values" `Quick of_string_invalid;
    test_case "gap suborder matches Tailwind" `Quick suborder_matches_tailwind;
    test_case "mixed gap/space order matches Tailwind" `Quick
      mixed_gap_space_order_matches_tailwind;
    test_case "mixed gap axis arbitrary order matches Tailwind" `Quick
      mixed_gap_axis_arbitrary_order_matches_tailwind;
    test_case "space-px CSS values" `Quick test_space_px_values;
    test_case "gap CSS values" `Quick test_css_values;
    test_case "arbitrary length grammar" `Quick test_arbitrary_length_grammar;
    test_case "arbitrary value decoder stages" `Quick
      test_arbitrary_value_decoder_stages;
    test_case "gap candidate boundaries" `Quick test_gap_candidate_boundaries;
  ]

let suite = ("gap", tests)
