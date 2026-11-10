(* Color stacks, persisting across pages like in dvipdfmx (see
   texpresso/src/dvi/dvi_color.c).

   - the main stack: "color push C", "color pop", "color C" (clears the stack),
     "pdf:bcolor C [S]" (push), "pdf:scolor C [S]" (set), "pdf:ecolor" (pop);
   - pdfcolorstacks: "pdfcolorstackinit N [page] [direct] (literal)", then
     "pdfcolorstack N push (literal)", "pop", "set (literal)", "current".

   A color is { fill; stroke }, each an [|r; g; b|] triple in [0, 1]; None
   means the default (black). Parsing starts from the current color, so that
   a literal setting only the fill color keeps the stroke color.

   (A port of renderer/color.js.) *)

type rgb = float array
type color = { fill : rgb; stroke : rgb }

let black = { fill = [| 0.; 0.; 0. |]; stroke = [| 0.; 0.; 0. |] }
(* Math.min(1, Math.max(0, v)), NaN kept *)
let clamp v = Float.min 1. (Float.max 0. v)
let rgb r g b = [| clamp r; clamp g; clamp b |]
let cmyk_to_rgb c m y k = rgb ((1. -. c) *. (1. -. k)) ((1. -. m) *. (1. -. k)) ((1. -. y) *. (1. -. k))

(* Components of gray, rgb or cmyk colors *)
let components_to_rgb n =
  let len = Array.length n in
  if len >= 4 then cmyk_to_rgb n.(0) n.(1) n.(2) n.(3)
  else if len >= 3 then rgb n.(0) n.(1) n.(2)
  else if len >= 1 then rgb n.(0) n.(0) n.(0)
  else [| 0.; 0.; 0. |]

let css_color (c : rgb) =
  let v x = Js.num_str (Js.round (x *. 255.)) in
  Printf.sprintf "rgb(%s,%s,%s)" (v c.(0)) (v c.(1)) (v c.(2))

let spaces = Js.re {|\s+|}

let named_re = Js.re ~flags:"i" "^[a-z]"
(* "rgb 1 0 0", "gray 0.5", "cmyk 0 1 1 0"; dvipdfmx also accepts "[1 0 0]"
   style arrays as in pdf:bcolor. None when not understood. *)
let parse_components spec =
  let t = Js.split spaces (Jstr.trim (Js.replace (Js.re ~flags:"g" {|[\[\]]|}) ~by:" " (Jstr.trim spec))) in
  let model = t.(0) in
  let named = Js.test named_re model in
  let n = Array.map Js.number (if named then Js.slice ~start:1 t else t) in
  if Array.exists Float.is_nan n then None
  else
    let len = Array.length n in
    let model = if named then Jstr.to_string model
      else match len with 1 -> "gray" | 3 -> "rgb" | 4 -> "cmyk" | _ -> "" in
    match model with
    | "rgb" -> if len >= 3 then Some (rgb n.(0) n.(1) n.(2)) else None
    | "gray" -> if len >= 1 then Some (rgb n.(0) n.(0) n.(0)) else None
    | "cmyk" -> if len >= 4 then Some (cmyk_to_rgb n.(0) n.(1) n.(2) n.(3)) else None
    | _ -> None

let parse_color spec = Option.map (fun c -> { fill = c; stroke = c }) (parse_components spec)

let set_color_re = Js.re {|^\s*(\[[^\]]*\]|[\d.\s]+?)\s*(\[[^\]]*\]|[\d.\s]+)?\s*$|}
(* pdf:bcolor FILL [STROKE], each a number list or an array *)
let parse_set_color args =
  match Js.exec set_color_re args with
  | None -> parse_color args
  | Some m ->
    let fill = parse_components (Option.get (Js.group m 1)) in
    let stroke = match Js.group m 2 with
      | Some s when not (Jstr.is_empty s) -> parse_components s
      | _ -> fill in
    match fill, stroke with Some fill, Some stroke -> Some { fill; stroke } | _ -> None

(* PDF literal such as "0 g 0 G" or "1 0 0 rg 1 0 0 RG" *)
let parse_pdf_color ?(base = black) literal =
  let tokens = Js.split spaces (Jstr.trim literal) in
  let fill = ref base.fill and stroke = ref base.stroke and found = ref false in
  Array.iteri (fun i tok ->
      let args n = components_to_rgb (Array.map Js.number (Js.slice ~start:(i - n) ~stop:i tokens)) in
      match Jstr.to_string tok with
      | "g" -> fill := args 1; found := true
      | "G" -> stroke := args 1; found := true
      | "rg" -> fill := args 3; found := true
      | "RG" -> stroke := args 3; found := true
      | "k" -> fill := args 4; found := true
      | "K" -> stroke := args 4; found := true
      | _ -> ())
    tokens;
  if !found then Some { fill = !fill; stroke = !stroke } else None

let literal_re = Js.re ~flags:"s" {|\((.*)\)|}
let pdf_literal text = Option.bind (Js.exec literal_re text) (fun m -> Js.group m 1)

(* A literal of a stack that is not a color (None: none, a color) *)
let is_code = function
  | None -> false
  | Some literal -> not (Jstr.is_empty (Jstr.trim literal)) && parse_pdf_color literal = None

type stack = {
  mutable origin : color option;
  mutable items : color option list;  (* the top first *)
  mutable page : bool;
  (* pdfcolorstacks: the literals, of the origin then of the items (some
     are not colors: transparency's "/TRP0 gs"), the last first *)
  mutable literals : Jstr.t option list;
}

let new_stack ?(origin = None) () = { origin; items = []; page = false; literals = [None] }
let clone_stack s = { s with origin = s.origin }
let literal s = match s.literals with l :: _ -> l | [] -> None
let top s = match s.items with c :: _ -> c | [] -> s.origin
let set_top s color = match s.items with _ :: rest -> s.items <- color :: rest | [] -> s.origin <- color
let pop s = match s.items with _ :: rest -> s.items <- rest | [] -> ()

type t = {
  mutable main : stack;
  mutable stacks : (float * stack) list; (* pdfcolorstack index → stack, in the order of their creation *)
  mutable current : color option;
  (* The PDF code of the last special that is not a color (a stack of
     transparency), for the renderer to run, or None *)
  mutable code : Jstr.t option;
}

let create () = { main = new_stack (); stacks = []; current = None; code = None }

let clone c =
  { main = clone_stack c.main; stacks = List.map (fun (i, s) -> (i, clone_stack s)) c.stacks;
    current = c.current; code = None }

(* The color at the beginning of a page: the main stack, then the stacks
   declared with "page". *)
let page_color c =
  List.fold_left (fun color (_, s) -> if s.page && not (is_code (literal s)) then top s else color)
    (top c.main) c.stacks

(* The PDF code that is not a color at the beginning of a page: that of the
   stacks declared with "page" *)
let page_code c =
  List.filter_map (fun (_, s) -> if s.page && is_code (literal s) then literal s else None) c.stacks

let set_stack c i s =
  if List.mem_assoc i c.stacks then c.stacks <- List.map (fun (j, t) -> if j = i then (j, s) else (j, t)) c.stacks
  else c.stacks <- c.stacks @ [i, s]

let color_push_re = Js.re ~flags:"s" {|^\s*color\s+(push|pop)\b\s*(.*)$|}
let color_re = Js.re ~flags:"s" {|^\s*color\s+(.*)$|}
let pdf_color_re = Js.re ~flags:"s" {|^\s*pdf:\s*(bcolor|scolor|ecolor)\b\s*(.*)$|}
let stack_init_re = Js.re ~flags:"s" {|^\s*pdfcolorstackinit\s+(\d+)\s*(.*)$|}
let page_re = Js.re {|^\s*page\b|}
let stack_re = Js.re ~flags:"s" {|^\s*pdfcolorstack\s+(\d+)\s+(push|pop|set|current)\b\s*(.*)$|}
(* Interpret a special. true if it is a color special, after updating
   current; false otherwise. *)
let special c text =
  c.code <- None;
  let exec re = Js.exec re text in
  let g m i = Option.value (Js.group m i) ~default:Jstr.empty in
  let done_ stack = c.current <- top stack; true in
  let stack = c.main in
  match exec color_push_re with
  | Some m ->
    (* An unknown color is pushed as the current one, so that the matching
       pop stays balanced. *)
    if Jstr.equal (g m 1) (Jstr.v "pop") then pop stack
    else stack.items <- (match parse_color (g m 2) with Some c -> Some c | None -> top stack) :: stack.items;
    done_ stack
  | None ->
  match exec color_re with
  | Some m ->
    (match parse_color (g m 1) with
     | Some color -> stack.items <- []; stack.origin <- Some color
     | None -> ());
    done_ stack
  | None ->
  match exec pdf_color_re with
  | Some m ->
    (* Arguments: FILL [STROKE], each a number list or an array *)
    let op = Jstr.to_string (g m 1) in
    (if op = "ecolor" then pop stack
     else match parse_set_color (g m 2) with
       | Some color -> if op = "bcolor" then stack.items <- Some color :: stack.items else set_top stack (Some color)
       | None -> ());
    done_ stack
  | None ->
  match exec stack_init_re with
  | Some m ->
    let literal = Option.value (pdf_literal (g m 2)) ~default:Jstr.empty in
    let stack = new_stack ~origin:(parse_pdf_color literal) () in
    stack.page <- Js.test page_re (g m 2);
    stack.literals <- [Some literal];
    set_stack c (Js.number (g m 1)) stack;
    (* (a stack of other code: nothing to run when declared) *)
    if is_code (Some literal) then true else done_ stack
  | None ->
  match exec stack_re with
  | Some m ->
    (match List.assoc_opt (Js.number (g m 1)) c.stacks with
     | None -> true (* undefined stack: ignored *)
     | Some stack ->
       let op = Jstr.to_string (g m 2) in
       if op = "pop" then begin
         if stack.items <> [] then begin
           pop stack;
           stack.literals <- List.tl stack.literals
         end
       end else if op <> "current" then begin
         (* An unknown literal keeps the color: the pop stays balanced *)
         let literal = Option.value (pdf_literal (g m 3)) ~default:Jstr.empty in
         let color = match parse_pdf_color ?base:(top stack) literal with Some c -> Some c | None -> top stack in
         if op = "push" then begin
           stack.items <- color :: stack.items;
           stack.literals <- Some literal :: stack.literals
         end else begin
           set_top stack color;
           stack.literals <- Some literal :: List.tl stack.literals
         end
       end;
       (* What dvipdfmx writes is the literal of the top: a color, or other
          PDF code, which does not change the color *)
       if is_code (literal stack) then (c.code <- literal stack; true)
       else done_ stack)
  | None -> false

(* The colors of the pages in a dark theme: white made bg, black fg (CSS
   colors), the lightness of the others inverted with their hue kept (an
   inversion, then a hue rotation of 180° as CSS's hue-rotate). A function
   of CSS colors (rgb() or rgba(), as css_color and the fonts make them;
   others kept), with its key. *)
let hue_half_turn = [| [| -0.574; 1.430; 0.144 |]; [| 0.426; 0.430; 0.144 |]; [| 0.426; 1.430; -0.856 |] |]

let rgba_re = Js.re {|^rgba?\(\s*([\d.]+)[\s,]+([\d.]+)[\s,]+([\d.]+)(?:[\s,/]+([\d.]+%?))?\s*\)$|}
let dark_palette bg fg =
  let re = rgba_re in
  let parse css = Option.map (fun m -> m) (Js.exec re css) in
  let channels css = Option.map (fun m -> Array.init 3 (fun i -> Js.number (Option.get (Js.group m (i + 1))) /. 255.)) (parse css) in
  match channels bg, channels fg with
  | Some b, Some f ->
    let cache = Hashtbl.create 64 in
    let recolor css =
      let key = Jstr.to_string css in
      match Hashtbl.find_opt cache key with
      | Some out -> out
      | None ->
        let out = match parse css with
          | None -> css
          | Some m ->
            let x = Array.init 3 (fun i -> Js.number (Option.get (Js.group m (i + 1))) /. 255.) in
            let c = Array.mapi (fun i row ->
                let h = row.(0) *. x.(0) +. row.(1) *. x.(1) +. row.(2) *. x.(2) in
                Js.num_str (Js.round (clamp (f.(i) -. (f.(i) -. b.(i)) *. h) *. 255.)))
                hue_half_turn in
            let c = String.concat "," (Array.to_list c) in
            Jstr.v (match Js.group m 4 with
                | None -> Printf.sprintf "rgb(%s)" c
                | Some a -> Printf.sprintf "rgba(%s,%s)" c (Jstr.to_string a)) in
        if Hashtbl.length cache > 4096 then Hashtbl.reset cache;
        Hashtbl.replace cache key out;
        out in
    Some (recolor, Jstr.to_string bg ^ " " ^ Jstr.to_string fg)
  | _ -> None

(* The bridge *)

let rgb_js (c : rgb) = Jv.of_array Jv.of_float c
let rgb_of_js v : rgb = Jv.to_array Jv.to_float v
let color_js = Js.nullable (fun c -> Jv.obj [| "fill", rgb_js c.fill; "stroke", rgb_js c.stroke |])
let numbers_of_js v = Jv.to_array Jv.to_float v (* (numbers: what the renderer gives) *)

let rec stacks_js t =
  let o = Jv.obj [|
      "_ml", Jv.repr t;
      "special", Jv.callback ~arity:1 (fun text -> Jv.of_bool (special t (Jv.to_jstr text)));
      "pageColor", Jv.callback ~arity:1 (fun _ -> color_js (page_color t));
      "pageCode", Jv.callback ~arity:1 (fun _ -> Jv.of_list Jv.of_jstr (page_code t));
      "clone", Jv.callback ~arity:1 (fun _ -> stacks_js (clone t));
    |] in
  Js.getter o "current" (fun () -> color_js t.current);
  Js.getter o "code" (fun () -> Js.nullable Jv.of_jstr t.code);
  o

let exports =
  Jv.obj [|
    "cmykToRgb", Jv.callback ~arity:4 (fun c m y k ->
        let f = Jv.to_float in rgb_js (cmyk_to_rgb (f c) (f m) (f y) (f k)));
    "componentsToRgb", Jv.callback ~arity:1 (fun n -> rgb_js (components_to_rgb (numbers_of_js n)));
    "cssColor", Jv.callback ~arity:1 (fun c ->
        let n = numbers_of_js c in
        Jv.of_string (css_color (Array.init 3 (fun i -> if i < Array.length n then n.(i) else nan))));
    "parsePdfColor", Jv.callback ~arity:2 (fun literal base ->
        let base = if Js.truthy base then Some { fill = rgb_of_js (Jv.get base "fill");
                                                 stroke = rgb_of_js (Jv.get base "stroke") } else None in
        match parse_pdf_color ?base (Jv.to_jstr literal) with Some c -> color_js (Some c) | None -> Jv.undefined);
    "ColorStacks", Jv.callback ~arity:1 (fun _ -> stacks_js (create ()));
    "darkPalette", Jv.callback ~arity:2 (fun bg fg ->
        match dark_palette (Jv.to_jstr bg) (Jv.to_jstr fg) with
        | None -> Jv.null
        | Some (recolor, key) ->
          let f = Jv.callback ~arity:1 (fun css -> Jv.of_jstr (recolor (Jv.to_jstr css))) in
          Jv.set f "key" (Jv.of_string key);
          f);
  |]
