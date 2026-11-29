let diff ?mode expected actual =
  Cascade_diff.Css_compare.diff ?mode expected actual

let uncovered ~html classes =
  let on_page = Hashtbl.create 256 in
  List.iter
    (fun candidate -> Hashtbl.replace on_page candidate ())
    (Source_scan.candidates html);
  List.filter (fun cls -> not (Hashtbl.mem on_page cls)) classes

let browser ~html ~classes ~tailwind ~tw =
  match uncovered ~html classes with
  | _ :: _ as missing ->
      Error
        (String.concat ""
           [
             "no element of the document carries ";
             String.concat ", " missing;
             ", so the browser would compare nothing for it";
           ])
  | [] -> Browser_compare.run ~html [ ("Tailwind", tailwind); ("tw", tw) ]

module Css = Cascade.Css
module Tree_diff = Cascade_diff.Tree_diff
module Strings = Set.Make (String)

(* What a screenshot cannot show: the pointer, hit testing and selection, the
   scroll machinery, and anything that only acts over time. *)
let unpainted_property name =
  List.mem name
    [
      "cursor";
      "pointer-events";
      "user-select";
      "-webkit-user-select";
      "touch-action";
      "caret-color";
      "-webkit-tap-highlight-color";
      "scroll-behavior";
    ]
  || List.exists
       (fun prefix -> String.starts_with ~prefix name)
       [
         "transition";
         "animation";
         "scroll-snap";
         "scroll-margin";
         "scroll-padding";
         "overscroll-behavior";
       ]

(* An entry of the diff: the property it names, with the two values when it is a
   value one side changed. *)
type entry = { name : string; values : (string * string) option }

let bare name = { name; values = None }

let statement_entries stmts =
  Css.Stylesheet.fold_declarations
    (fun acc decls ->
      List.map (fun d -> bare (Css.declaration_name d)) decls @ acc)
    [] stmts

let declaration_entries decls =
  List.map (fun d -> bare (Css.declaration_name d)) decls

let rule_entries : Tree_diff.rule_diff -> entry list = function
  | Added { declarations; _ }
  | Removed { declarations; _ }
  | Selector_changed { declarations; _ }
  | Rearranged { declarations; _ } ->
      declaration_entries declarations
  | Content_changed
      { property_changes; added_properties; removed_properties; _ } ->
      List.map
        (fun (d : Tree_diff.declaration) ->
          {
            name = d.property_name;
            values = Some (d.expected_value, d.actual_value);
          })
        property_changes
      @ List.map (fun (name, _) -> bare name) added_properties
      @ List.map (fun (name, _) -> bare name) removed_properties
  | Reordered { old_declarations; new_declarations; _ } ->
      List.concat_map declaration_entries
        (Option.to_list old_declarations @ Option.to_list new_declarations)
  | Regrouped _ -> []

let rec container_entries : Tree_diff.container_diff -> entry list = function
  | Added info | Removed info | Reordered { info; _ } ->
      statement_entries info.rules
  | Modified { rule_changes; container_changes; _ } ->
      List.concat_map rule_entries rule_changes
      @ List.concat_map container_entries container_changes
  | Block_structure_changed { expected_blocks; actual_blocks; _ } ->
      List.concat_map
        (fun (_, stmts) -> statement_entries stmts)
        (expected_blocks @ actual_blocks)

(* [var(] and the custom property it names, as far as CSS Syntax 3 sec. 4.2's
   ident code points run. *)
let var_re =
  Re.compile
    (Re.seq
       [
         Re.str "var(";
         Re.rep Re.space;
         Re.group
           (Re.seq
              [
                Re.str "--";
                Re.rep
                  (Re.alt
                     [
                       Re.alnum;
                       Re.set "-_";
                       Re.rg (Char.chr 0x80) (Char.chr 0xff);
                     ]);
              ]);
       ])

(* The span of each [var(NAME)] or [var(NAME, fallback)] in [text], as [(start,
   stop)] with [stop] past the closing parenthesis. *)
let var_spans name text =
  let n = String.length text in
  let rec close i depth =
    if i >= n then None
    else
      match text.[i] with
      | '(' -> close (i + 1) (depth + 1)
      | ')' when depth = 0 -> Some (i + 1)
      | ')' -> close (i + 1) (depth - 1)
      | _ -> close (i + 1) depth
  in
  Re.all var_re text
  |> List.filter_map (fun group ->
      if String.equal (Re.Group.get group 1) name then
        Option.map
          (fun stop -> (Re.Group.start group 0, stop))
          (close (Re.Group.stop group 1) 0)
      else None)

(* [text] with every [var(NAME ...)] replaced by [value]: what the reader
   computes once the binding substitutes. *)
let substitute ~name ~value text =
  let buf = Buffer.create (String.length text) in
  let last =
    List.fold_left
      (fun from (start, stop) ->
        if start < from then from
        else (
          Buffer.add_string buf (String.sub text from (start - from));
          Buffer.add_string buf value;
          stop))
      0 (var_spans name text)
  in
  Buffer.add_string buf (String.sub text last (String.length text - last));
  Buffer.contents buf

(* For each custom property, the declarations that read it, as their property
   and printed value, over both sheets. *)
let readers sheets =
  let table = Hashtbl.create 64 in
  let add decl =
    let reader = Css.declaration_name decl in
    let text = Css.declaration_value ~minify:true decl in
    Re.all var_re text
    |> List.map (fun group -> Re.Group.get group 1)
    |> List.sort_uniq String.compare
    |> List.iter (fun name ->
        if not (List.mem (reader, text) (Hashtbl.find_all table name)) then
          Hashtbl.add table name (reader, text))
  in
  List.iter
    (fun css ->
      match Css.of_string css with
      | Error _ -> ()
      | Ok parse ->
          Css.Stylesheet.iter_declarations (List.iter add) parse.Css.stylesheet)
    sheets;
  table

let is_custom name = String.starts_with ~prefix:"--" name

(* Whether some property a render cannot see reads [name], directly or through
   other custom properties. A binding nothing reads changes nothing. *)
let reaches_unpainted readers name =
  let rec go seen name =
    if not (is_custom name) then unpainted_property name
    else if Strings.mem name seen then false
    else
      let seen = Strings.add name seen in
      List.exists
        (fun (reader, _) -> go seen reader)
        (Hashtbl.find_all readers name)
  in
  go Strings.empty name

(* Whether [expected] and [actual], bound to [name], compute the same in every
   property a render cannot see that reads them. Each reader's grammar decides,
   once the binding substitutes into it. *)
let settles readers name expected actual =
  let rec go seen name expected actual =
    Strings.mem name seen
    ||
    let seen = Strings.add name seen in
    List.for_all
      (fun (reader, text) ->
        let e = substitute ~name ~value:expected text
        and a = substitute ~name ~value:actual text in
        if is_custom reader then go seen reader e a
        else
          (not (unpainted_property reader))
          || Cascade_diff.Css_compare.equivalent_value ~property:reader e a)
      (Hashtbl.find_all readers name)
  in
  go Strings.empty name expected actual

let unsettled readers { name; values } =
  match values with
  | _ when not (is_custom name) -> unpainted_property name
  | Some (expected, actual) -> not (settles readers name expected actual)
  | None -> reaches_unpainted readers name

let unpainted ~expected ~actual (diff : Cascade_diff.Css_compare.t) =
  match diff.result with
  | Tree_diff { rules; containers; _ } ->
      let readers = readers [ expected; actual ] in
      List.concat_map rule_entries rules
      @ List.concat_map container_entries containers
      |> List.filter (unsettled readers)
      |> List.map (fun entry -> entry.name)
      |> List.sort_uniq String.compare
  | String_diff _ | No_diff | Both_errors _ | Expected_error _ | Actual_error _
    ->
      []
