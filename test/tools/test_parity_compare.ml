(* What [Parity_compare] hands the browser, and what it refuses to. *)

open Alcotest

(* The element holds text, so the padding it takes moves pixels: an empty
   element paints nothing for the raster to compare. *)
let page = "<!doctype html><div class=\"p-4 hover:underline\">x</div>"

let test_uncovered_names_what_the_page_lacks () =
  check (list string) "the class the page does not carry" [ "m-2" ]
    (Tw_tools.Parity_compare.uncovered ~html:page
       [ "p-4"; "m-2"; "hover:underline" ])

(* A refusal happens before any browser is looked for, so it holds on a machine
   with none. *)
let test_browser_refuses_an_uncovered_class () =
  match
    Tw_tools.Parity_compare.browser ~html:page ~classes:[ "m-2" ]
      ~tailwind:".m-2{margin:.5rem}" ~tw:".m-2{margin:.5rem}"
  with
  | Error reason ->
      check bool "the reason names the class" true
        (Astring.String.is_infix ~affix:"m-2" reason)
  | Ok _ -> fail "an uncovered class was compared"

(* The two sheets reach the browser as the two sides: a declaration changed on
   tw's renders differently, and the difference is reported on the property it
   writes. *)
let test_browser_reports_a_changed_declaration () =
  match (Browser.node_binary (), Browser.chrome_binary ()) with
  | (None, _ | _, None) when Sys.getenv_opt "TW_BROWSER_TESTS" = Some "1" ->
      fail "TW_BROWSER_TESTS=1 but no node or headless Chromium"
  | None, _ | _, None -> skip ()
  | Some _, Some _ -> (
      match
        Tw_tools.Parity_compare.browser ~html:page ~classes:[ "p-4" ]
          ~tailwind:".p-4{padding:1rem}" ~tw:".p-4{padding:2rem}"
      with
      | Error reason -> fail reason
      | Ok report ->
          check bool "the render differs" false
            (Browser_compare.identical report);
          check bool "padding-top differs" true
            (List.exists
               (fun (d : Browser_compare.difference) ->
                 String.equal d.property "padding-top"
                 && String.equal d.first "16px"
                 && String.equal d.second "32px")
               report.differences))

(* The properties of [expected] against [actual] that a render cannot settle. *)
let unpainted expected actual =
  Tw_tools.Parity_compare.unpainted ~expected ~actual
    (Tw_tools.Parity_compare.diff ~mode:`Canonical expected actual)

(* docs/parity.md: a render only sees what it paints, so a changed [cursor] or
   transition timing stays a difference where a changed colour does not. *)
let test_unpainted_names_what_paints_nothing () =
  check (list string) "the pointer and the timing"
    [ "cursor"; "transition-duration" ]
    (unpainted ".a{color:red;cursor:pointer;transition-duration:.1s}"
       ".a{color:blue;cursor:default;transition-duration:.2s}");
  check (list string) "a colour is the render's to judge" []
    (unpainted ".a{color:red}" ".a{color:blue}")

(* A custom property acts through what reads it: one only [color] reads is the
   render's, one a [transition-duration] reads is judged by that property's
   grammar once it substitutes, and one nothing reads changes nothing. *)
let test_unpainted_follows_custom_properties () =
  check (list string) "read by a colour" []
    (unpainted ".a{--c:red;color:var(--c)}" ".a{--c:blue;color:var(--c)}");
  check (list string) "a different timing" [ "--d" ]
    (unpainted ".a{--d:1s;transition-duration:var(--d,3s)}"
       ".a{--d:2s;transition-duration:var(--d,3s)}");
  check (list string) "one timing spelled twice" []
    (unpainted ".a{--d:1s;transition-duration:var(--d)}"
       ".a{--d:1000ms;transition-duration:var(--d)}");
  check (list string) "read by nothing" [] (unpainted ".a{--x:1}" ".a{--x:2}")

let suite =
  ( "parity_compare",
    [
      test_case "uncovered names what the page lacks" `Quick
        test_uncovered_names_what_the_page_lacks;
      test_case "browser refuses an uncovered class" `Quick
        test_browser_refuses_an_uncovered_class;
      test_case "unpainted names what paints nothing" `Quick
        test_unpainted_names_what_paints_nothing;
      test_case "unpainted follows custom properties" `Quick
        test_unpainted_follows_custom_properties;
      test_case "browser reports a changed declaration" `Slow
        test_browser_reports_a_changed_declaration;
    ] )
