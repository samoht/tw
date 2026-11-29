(* The half of a render verdict a render cannot give: a canonical difference
   between two sheets on a property that paints nothing (docs/parity.md). The
   examples run it where the canonical diff lists a difference, before the
   render that settles the rest.

   Usage: unpainted_check A.css B.css *)

let read path = In_channel.with_open_bin path In_channel.input_all

let () =
  match Sys.argv with
  | [| _; a; b |] -> (
      let expected = read a and actual = read b in
      let diff =
        Tw_tools.Parity_compare.diff ~mode:`Canonical expected actual
      in
      match Tw_tools.Parity_compare.unpainted ~expected ~actual diff with
      | [] -> ()
      | names ->
          Fmt.pr
            "%s and %s differ on %s, which paint nothing a render can compare@."
            a b (String.concat ", " names);
          exit 1)
  | _ ->
      prerr_endline "usage: unpainted_check A.css B.css";
      exit 2
