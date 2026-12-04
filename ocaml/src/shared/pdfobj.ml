(* (A port of renderer/pdfobj.js.) *)

(* The references: "@name" of dvipdfmx (an object number), or "N G R" *)
type ref_key = Num_ref of int | Text_ref of string

let equal_ref_key a b = match a, b with
  | Num_ref a, Num_ref b -> Int.equal a b
  | Text_ref a, Text_ref b -> String.equal a b
  | _ -> false

(* Tables of references, and of object numbers *)
module Refs = Hashtbl.Make (struct
    type t = ref_key
    let equal = equal_ref_key
    let hash = function Num_ref n -> n | Text_ref s -> String.hash s
  end)
module Smap = Map.Make (String)
module Imap = Map.Make (Int)

type value =
  | Num of float
  | Bool of bool
  | Null
  | Name of string
  | Str of string                 (* bytes *)
  | Array of value array          (* (never changed: pdf:put makes a new one) *)
  | Dict of dict
  | Ref of ref_key
  | Op of string                  (* keywords *)
  | Dict_end | Array_end          (* (">>", "]" where a value was expected) *)

(* A dictionary: entries in the order they were made (a Map of JavaScript),
   and for streams, images and forms what else they have. Persistent: a
   change makes a new one (the store of a run keeps its versions) *)
and dict = {
  entries : (value * int) Smap.t;   (* key → value, rank in order *)
  order : string Imap.t;            (* rank → key *)
  next : int;                       (* the rank of the next key *)
  stream : string option;
  file : string option;     (* pdf:image: the file (UTF-8) *)
  xf : xform option;        (* pdf:image: its dimensions *)
  dvi : dvi option;         (* pdf:bxobj: the form as DVI *)
}

(* Dimensions and transformations of dvipdfmx specials (parse_xform_or_dim,
   xdv.ml): in bp, NaN when absent *)
and xform = {
  ctm : float array; width : float; height : float; depth : float;
  bbox : float array option; clip : float; hide : bool; page : float; pagebox : string option;
}

(* A form recorded from DVI: the offsets of its contents, its bytes (those
   of the output from start), and the font then *)
and dvi = { start : int; end_ : int; font : int; fbytes : Brr.Tarray.uint8 }

let equal_dvi a b = Int.equal a.start b.start && Int.equal a.end_ b.end_ && Int.equal a.font b.font

let empty_dict =
  { entries = Smap.empty; order = Imap.empty; next = 0; stream = None; file = None; xf = None; dvi = None }

let get (d : dict) key = Option.map fst (Smap.find_opt key d.entries)
(* (a key set again keeps its rank; deleted, then set: the last) *)
let set (d : dict) key v =
  match Smap.find_opt key d.entries with
  | Some (_, rank) -> { d with entries = Smap.add key (v, rank) d.entries }
  | None -> { d with entries = Smap.add key (v, d.next) d.entries; order = Imap.add d.next key d.order; next = d.next + 1 }
let delete (d : dict) key =
  match Smap.find_opt key d.entries with
  | Some (_, rank) -> { d with entries = Smap.remove key d.entries; order = Imap.remove rank d.order }
  | None -> d
let iter f (d : dict) =
  Imap.iter (fun _ key -> match Smap.find_opt key d.entries with Some (v, _) -> f key v | None -> ()) d.order
let entries d = let l = ref [] in iter (fun k v -> l := (k, v) :: !l) d; List.rev !l

let is_white c = c = 32 || c = 10 || c = 13 || c = 9 || c = 12 || c = 0
let is_delim c = c = 40 || c = 41 || c = 60 || c = 62 || c = 91 || c = 93 || c = 123 || c = 125 || c = 47 || c = 37
(* Characters of dvipdfmx names (@name) *)
let is_ident c = c > 32 && c < 127 && not (is_delim c)

type token = V of value | Open_dict | Open_array | At of string

(* Tokens of PDF syntax over bytes: from pos to end_ *)
type lexer = { text : string; mutable pos : int; end_ : int }

let lexer ?(pos = 0) ?end_ text = { text; pos; end_ = Option.value end_ ~default:(String.length text) }

(* text.charCodeAt(i): -1 out of the text *)
let code t i = if i >= 0 && i < String.length t then Char.code (String.unsafe_get t i) else -1

let skip_space l =
  let t = l.text and stop = ref false in
  while not !stop && l.pos < l.end_ do
    let c = code t l.pos in
    if is_white c then l.pos <- l.pos + 1
    else if c = 37 then (* comment *)
      while l.pos < l.end_ && t.[l.pos] <> '\n' && t.[l.pos] <> '\r' do l.pos <- l.pos + 1 done
    else stop := true
  done

let hex_value c = match c with
  | '0' .. '9' -> Char.code c - 48 | 'a' .. 'f' -> Char.code c - 87 | 'A' .. 'F' -> Char.code c - 55 | _ -> -1

(* /^[+-]?(\d+\.?\d*|\.\d+)$/ *)
let is_number w =
  let n = String.length w in
  let i = ref (if n > 0 && (w.[0] = '+' || w.[0] = '-') then 1 else 0) in
  let digits () = let s = !i in while !i < n && w.[!i] >= '0' && w.[!i] <= '9' do incr i done; !i > s in
  if !i < n && w.[!i] = '.' then (incr i; digits () && !i = n)
  else digits () && (if !i < n && w.[!i] = '.' then (incr i; ignore (digits ()); !i = n) else !i = n)

let literal_string l =
  let t = l.text and n = String.length l.text in
  let ch i = if i < n then Some t.[i] else None in
  let depth = ref 0 and out = Buffer.create 16 and stop = ref false in
  l.pos <- l.pos + 1;
  while not !stop && l.pos < l.end_ do
    let c = t.[l.pos] in
    l.pos <- l.pos + 1;
    if c = '\\' then begin
      let e = ch l.pos in
      l.pos <- l.pos + 1;
      match e with
      | Some 'n' -> Buffer.add_char out '\n' | Some 'r' -> Buffer.add_char out '\r'
      | Some 't' -> Buffer.add_char out '\t' | Some 'b' -> Buffer.add_char out '\b'
      | Some 'f' -> Buffer.add_char out '\012'
      | Some ('0' .. '7' as d) ->
        let v = ref (Char.code d - 48) and k = ref 1 in
        while !k < 3 && (match ch l.pos with Some ('0' .. '7') -> true | _ -> false) do
          v := !v * 8 + Char.code t.[l.pos] - 48; l.pos <- l.pos + 1; incr k
        done;
        Buffer.add_char out (Char.chr (!v land 255))
      | Some '\r' -> if (match ch l.pos with Some '\n' -> true | _ -> false) then l.pos <- l.pos + 1
      | Some '\n' | None -> ()
      | Some e -> Buffer.add_char out e
    end
    else if c = '(' then (incr depth; Buffer.add_char out c)
    else if c = ')' then (if !depth = 0 then stop := true else (decr depth; Buffer.add_char out c))
    else Buffer.add_char out c
  done;
  Str (Buffer.contents out)

let hex_string l =
  let t = l.text in
  let close = match String.index_from_opt t l.pos '>' with Some i -> i | None -> -1 in
  let end_ = if close < 0 || close > l.end_ then l.end_ else close in
  let hex = Buffer.create 16 in
  for i = l.pos + 1 to Int.min end_ (String.length t) - 1 do if hex_value t.[i] >= 0 then Buffer.add_char hex t.[i] done;
  if Buffer.length hex mod 2 = 1 then Buffer.add_char hex '0';
  l.pos <- end_ + 1;
  let hex = Buffer.contents hex in
  Str (String.init (String.length hex / 2) (fun i -> Char.chr (16 * hex_value hex.[2 * i] + hex_value hex.[2 * i + 1])))

(* "#xx" of names *)
let decode_name s =
  if not (String.contains s '#') then s
  else begin
    let b = Buffer.create (String.length s) and n = String.length s and i = ref 0 in
    while !i < n do
      if s.[!i] = '#' && !i + 2 < n && hex_value s.[!i + 1] >= 0 && hex_value s.[!i + 2] >= 0 then begin
        Buffer.add_char b (Char.chr (16 * hex_value s.[!i + 1] + hex_value s.[!i + 2])); i := !i + 3
      end else (Buffer.add_char b s.[!i]; incr i)
    done;
    Buffer.contents b
  end

(* The next token, or None at the end *)
let token l =
  skip_space l;
  if l.pos >= l.end_ then None
  else begin
    let t = l.text and start = l.pos in
    let c = code t start in
    let advance_word () =
      while l.pos < l.end_ && not (is_white (code t l.pos)) && not (is_delim (code t l.pos)) do l.pos <- l.pos + 1 done in
    Some (
      if c = 40 then V (literal_string l)
      else if c = 60 then
        (if code t (start + 1) = 60 then (l.pos <- l.pos + 2; Open_dict) else V (hex_string l))
      else if c = 62 then (l.pos <- l.pos + (if code t (start + 1) = 62 then 2 else 1); V Dict_end)
      else if c = 91 then (l.pos <- l.pos + 1; Open_array)
      else if c = 93 then (l.pos <- l.pos + 1; V Array_end)
      else if c = 123 || c = 125 then (l.pos <- l.pos + 1; V (Op (String.make 1 t.[start])))
      else if c = 47 then begin
        l.pos <- l.pos + 1;
        advance_word ();
        V (Name (decode_name (String.sub t (start + 1) (l.pos - start - 1))))
      end
      else if c = 64 then begin (* @name *)
        l.pos <- l.pos + 1;
        while l.pos < l.end_ && is_ident (code t l.pos) do l.pos <- l.pos + 1 done;
        At (String.sub t (start + 1) (l.pos - start - 1))
      end
      else begin
        advance_word ();
        if l.pos = start then (l.pos <- l.pos + 1; V (Op (String.make 1 t.[start])))
        else
          let word = String.sub t start (l.pos - start) in
          if is_number word then V (Num (Js.number (Js.of_bytes word)))
          else match word with
            | "true" -> V (Bool true) | "false" -> V (Bool false) | "null" -> V Null
            | _ -> V (Op word)
      end)
  end

let number_text f = Js.num_str f

(* Whether sub is at p in text *)
let at_ text sub p =
  let k = String.length sub in
  p >= 0 && p + k <= String.length text &&
  (let rec go i = i = k || (String.unsafe_get text (p + i) = String.unsafe_get sub i && go (i + 1)) in go 0)

(* text.indexOf(sub, from), text.lastIndexOf(sub) *)
let index_sub text sub from =
  let n = String.length text in
  let rec go p = if p + String.length sub > n then -1 else if at_ text sub p then p else go (p + 1) in
  go (Int.max 0 from)
let last_index_sub text sub =
  let rec go p = if p < 0 then -1 else if at_ text sub p then p else go (p - 1) in
  go (String.length text - String.length sub)

(* The store's side of parsing: "@name" *)
type resolver = { ref : string -> value }

(* Parse one object; resolve "@name" (created if missing). None at the end
   of input. *)
let rec parse_object ?tok l (resolver : resolver option) =
  let tok = match tok with Some t -> Some t | None -> token l in
  match tok with
  | None -> None
  | Some Open_dict ->
    let rec loop dict =
      match token l with
      | None | Some (V Dict_end) -> dict
      | Some (V (Name key)) ->
        (match parse_object l resolver with
         | None -> dict
         | Some value -> loop (set dict key value))
      | Some _ -> loop dict in
    Some (Dict (loop empty_dict))
  | Some Open_array ->
    let array = Dynarray.create () in
    let rec loop () =
      match token l with
      | None | Some (V Array_end) -> ()
      | Some t ->
        (match parse_object ~tok:t l resolver with
         | Some (Op "R") when Dynarray.length array >= 2 ->
           (* "N G R" references *)
           let n = Dynarray.length array in
           (* (as JavaScript prints them in "N G R": a symbol throws) *)
           let rec text ?(in_array = false) v = match v with
             | Num f -> number_text f
             | Bool b -> string_of_bool b
             | Null -> if in_array then "" else "null"
             | Name _ | Str _ | Dict _ | Ref _ | Op _ -> "[object Object]"
             | Array a -> String.concat "," (List.map (text ~in_array:true) (Array.to_list a))
             | Dict_end | Array_end -> Js_error.throw ~name:(Jstr.v "TypeError") (Jstr.v "Cannot convert a Symbol value to a string") in
           let r = Ref (Text_ref (text (Dynarray.get array (n - 2)) ^ " " ^ text (Dynarray.get array (n - 1)))) in
           Dynarray.truncate array (n - 2);
           Dynarray.add_last array r
         | Some value -> Dynarray.add_last array value
         | None -> ());
        loop () in
    loop ();
    Some (Array (Dynarray.to_array array))
  | Some (At name) -> Some (match resolver with Some r -> r.ref name | None -> Null)
  | Some (V v) -> Some v

(* Parse a content stream: on_op operator operands for each operator.
   Exceptions of on_op go to on_error, and interpretation continues. *)
let parse_content ?resolver ?(on_error = raise) text on_op =
  let l = lexer text in
  let operands = Dynarray.create () in
  let rec loop () =
    match token l with
    | None -> ()
    | Some (V (Op "BI")) -> (* inline image: skipped *)
      let ei = index_sub text "EI" l.pos in
      l.pos <- (if ei < 0 then l.end_ else ei + 2);
      Dynarray.clear operands;
      loop ()
    | Some (V (Op op)) ->
      (try on_op op (Dynarray.to_array operands) with e -> on_error e);
      Dynarray.clear operands;
      loop ()
    | Some (V (Dict_end | Array_end)) -> loop ()
    | Some tok ->
      (match parse_object ~tok l resolver with Some v -> Dynarray.add_last operands v | None -> ());
      loop () in
  loop ()

(* Merge src into dst; with deep, sub-dictionaries are merged too (used for
   resources: "pdf:put @resources << /ExtGState << ... >> >>"). *)
let rec merge_dict dst src deep =
  let dst = ref dst in
  iter (fun key value ->
      dst := match get !dst key, value with
        | Some (Dict old), Dict v when deep && old != v -> set !dst key (Dict (merge_dict old v false))
        | _ -> set !dst key value)
    src;
  !dst

(* Find the "stream" keyword following a dictionary *)
let find_stream_keyword text from =
  let n = String.length text in
  let rec search p =
    match String.index_from_opt text p 's' with
    | None -> -1
    | Some p ->
      if at_ text "stream" p then begin
        if p + 6 < n && not (is_white (code text (p + 6))) then search (p + 1)
        else begin
          let q = ref p in
          while !q > from && is_white (code text (!q - 1)) do decr q done;
          if at_ text ">>" (!q - 2) then p else search (p + 1)
        end
      end else search (p + 1) in
  if from >= n then -1 else search from

(* A form being recorded (pdf:bxobj ... pdf:exobj) *)
type form = { num : int option; dict : dict; start : int; font : int }

(* The objects of a run, persistent: what its specials made, each special
   applied once to the values of this run (a rollback restores those of the
   page it resumes after: xdv.ml). Object numbers: None for the undefined
   of JavaScript (@resources named as an object), -1 here. *)
type run = {
  objects : value Imap.t;
  resources : dict;              (* the page resources (pdf:put @resources) *)
  forms : form list;             (* being recorded, the last first *)
}

let empty_run = { objects = Imap.empty; resources = empty_dict; forms = [] }

(* The store of a document: the run now, and the references, never rolled
   back: the numbers of the names (a name keeps its number across runs),
   the latest value of each object, made by any run, and the latest page
   resources. The pages are drawn with those: an object defined later in
   the document, or filled later (pgf's resources), is there for the pages
   before, and stays over a rollback until the run makes it again. *)
type store = {
  names : int Js.Strings.t;                  (* @name → object number *)
  mutable count : int;
  latest : value Js.Ints.t;                  (* object number → latest value *)
  mutable latest_resources : dict;
  mutable run : run;
  (* The objects referred to but not defined yet, while a page is drawn
     (render.ml): LuaTeX's XDV defines pgf's resources at the end *)
  mutable missing : unit Refs.t option;
}

let create () =
  { names = Js.Strings.create 64; count = 0; latest = Js.Ints.create 64; latest_resources = empty_dict;
    run = empty_run; missing = None }

let key = function Some n -> n | None -> -1

let run s = s.run
let restore s run = s.run <- run
let open_forms run = List.length run.forms
let drop_forms s = s.run <- { s.run with forms = [] }

let find s num = Js.Ints.find_opt s.latest (key num)
let defined s n = Js.Ints.mem s.latest n
let page_resources s = s.latest_resources
let set_missing s m = s.missing <- m

(* An object made by a special: in the run, and the latest *)
let define s num v =
  let k = key num in
  s.run <- { s.run with objects = Imap.add k v s.run.objects };
  Js.Ints.replace s.latest k v

(* The resources of the form being recorded, or of the pages (in the
   run); set_resources: changed *)
let current_resources s =
  match s.run.forms with
  | form :: _ -> (match get form.dict "Resources" with Some (Dict d) -> d | _ -> empty_dict)
  | [] -> s.run.resources
let set_resources s d =
  match s.run.forms with
  | form :: rest -> s.run <- { s.run with forms = { form with dict = set form.dict "Resources" (Dict d) } :: rest }
  | [] -> s.run <- { s.run with resources = d }; s.latest_resources <- d

(* store.ref(name): a reference, or the resources (of the form being
   recorded, or the latest of the pages) *)
let ref_ s name =
  if name = "resources" then Dict (match s.run.forms with _ :: _ -> current_resources s | [] -> s.latest_resources)
  else
    let num = match Js.Strings.find_opt s.names name with
      | Some n -> n
      | None -> s.count <- s.count + 1; Js.Strings.replace s.names name s.count; s.count in
    Ref (Num_ref num)

let resolver s = Some { ref = ref_ s }

let resolve s value =
  let rec go i value =
    match value with
    | Some (Ref key) when i < 8 ->
      let v = match key with Num_ref n -> Js.Ints.find_opt s.latest n | Text_ref _ -> None in
      let v = match v with Some Null | None ->
        (match s.missing with Some m -> Refs.replace m key () | None -> ()); Null
        | Some v -> v in
      go (i + 1) (Some v)
    | Some v -> v
    | None -> Null in
  go 0 value

(* Resolved dictionary entry *)
let get_entry s dict key =
  match resolve s (Some dict) with
  | Dict d -> resolve s (get d key)
  | _ -> Null

(* "@name" at the beginning of args: the object number, and the rest *)
let name_re = Js.re {|^\s*@([!"#$&'*+,\-.0-9:;=?@A-Z\\^_`a-z|~]+)|}
let parse_name s args =
  match Js.exec name_re (Js.of_bytes args) with
  | None -> None
  | Some m ->
    let name = Js.to_bytes (Option.get (Js.group m 1)) in
    let num = match ref_ s name with Ref (Num_ref n) -> Some n | _ -> None in
    Some (num, String.sub args (Brr.Regexp.Result.stop_index m) (String.length args - Brr.Regexp.Result.stop_index m))

let rest_from args i = String.sub args i (String.length args - i)

(* pdf:obj @name OBJECT | pdf:obj @name DICT stream DATA endstream *)
let obj s args =
  match parse_name s args with
  | None -> ()
  | Some (num, rest) ->
    let kw = find_stream_keyword rest 0 in
    match parse_object (lexer ~end_:(if kw >= 0 then kw else String.length rest) rest) (resolver s) with
    | None -> ()
    | Some value ->
      let value = match value with
        | Dict d when kw >= 0 ->
          let data = ref (kw + 6) in
          let at i = if i >= 0 && i < String.length rest then Some rest.[i] else None in
          if (match at !data with Some '\r' -> true | _ -> false) then incr data;
          if (match at !data with Some '\n' -> true | _ -> false) then incr data;
          let end_ = ref (last_index_sub rest "endstream") in
          let data = !data in
          if !end_ < data then end_ := String.length rest;
          let crlf i = match at i with Some ('\r' | '\n') -> true | _ -> false in
          if !end_ > data && crlf (!end_ - 1) then decr end_;
          if !end_ > data && crlf (!end_ - 1) then decr end_;
          Dict { d with stream = Some (if !end_ > data then String.sub rest data (!end_ - data) else "") }
        | v -> v in
      define s num value

let resources_re = Js.re {|^\s*@resources(?=[\s<]|$)|}

(* pdf:put @name OBJECT... | pdf:put @resources DICT: into the value of
   this run *)
let put s args =
  match Js.exec resources_re (Js.of_bytes args) with
  | Some m ->
    let l = lexer (rest_from args (Brr.Regexp.Result.stop_index m)) in
    let rec loop d =
      match parse_object l (resolver s) with
      | None -> d
      | Some (Dict v) -> loop (merge_dict d v true)
      | Some _ -> loop d in
    let before = current_resources s in
    let after = loop before in
    if after != before then set_resources s after
  | None ->
    match parse_name s args with
    | None -> ()
    | Some (num, rest) ->
      let l = lexer rest in
      let rec loop target =
        match parse_object l (resolver s) with
        | None -> target
        | Some value ->
          loop (match target, value with
              | None, _ when Option.is_some num -> Some value
              | Some (Dict t), Dict v -> Some (Dict (merge_dict t v false))
              | Some (Array t), Array v -> Some (Array (Array.append t v))
              | Some (Array t), v -> Some (Array (Array.append t [| v |]))
              | t, _ -> t) in
      let before = Imap.find_opt (key num) s.run.objects in
      match loop before, before with
      | Some v, Some b when v == b -> ()
      | Some v, _ -> define s num v
      | None, _ -> ()

(* pdf:stream @name (DATA) [DICT] *)
let stream s args =
  match parse_name s args with
  | None -> ()
  | Some (num, rest) ->
    let l = lexer rest in
    match parse_object l (resolver s) with
    | Some (Str data) ->
      let dict = match parse_object l (resolver s) with Some (Dict d) -> d | _ -> empty_dict in
      let dict = delete (delete dict "Filter") "DecodeParms" in
      define s num (Dict { dict with stream = Some data })
    | _ -> ()

(* pdf:image @name ...: a named image, for pdf:uxobj *)
let image s num xf file =
  let dict = set (set empty_dict "Type" (Name "XObject")) "Subtype" (Name "Image") in
  define s num (Dict { dict with file = Some file; xf = Some xf })

let floats a = Array (Array.map (fun f -> Num f) a)

(* pdf:bxobj @name [dimensions]; start is the DVI offset after the special *)
let begin_form s args start font parse_dims =
  match parse_name s args with
  | None -> false
  | Some (num, rest) ->
    let xf : xform = parse_dims rest in
    let z x = if Float.is_nan x then 0. else x in
    let bbox = match xf.bbox with
      | Some b -> b
      | None -> [| 0.; (if Float.is_nan xf.depth then 0. else -. xf.depth); z xf.width; z xf.height |] in
    let dict = List.fold_left (fun d (k, v) -> set d k v) empty_dict
        [ "Type", Name "XObject"; "Subtype", Name "Form"; "BBox", floats bbox; "Resources", Dict empty_dict ] in
    s.run <- { s.run with forms = { num; dict; start; font } :: s.run.forms };
    true

(* pdf:exobj [DICT]; end_ is the DVI offset of the special; bytes start
   end_: the bytes of the output from the start of the form to it *)
let end_form s args end_ bytes =
  match s.run.forms with
  | [] -> false
  | form :: rest ->
    s.run <- { s.run with forms = rest };
    let dict = match parse_object (lexer args) (resolver s) with
      | Some (Dict attr) -> merge_dict form.dict attr false
      | _ -> form.dict in
    define s form.num (Dict { dict with dvi = Some { start = form.start; end_; font = form.font; fbytes = bytes form.start end_ } });
    true

(* The values as JavaScript sees them in arithmetic and tests. A value of
   the wrong type where a number is expected is NaN, or the default given
   (JavaScript would carry the object along: a deliberate difference, for
   malformed PDF only). *)

(* !!v *)
let truthy = function
  | Num f -> not (f = 0. || Float.is_nan f)
  | Bool b -> b
  | Null -> false
  | _ -> true

(* typeof v === 'number' ? v : d, of a value or undefined *)
let num ?(d = 0.) = function Some (Num f) -> f | _ -> d

(* Number(v) *)
let rec to_number = function
  | Num f -> f
  | Bool b -> if b then 1. else 0.
  | Null -> 0.
  | Array [||] -> 0.
  | Array [| v |] -> to_number v
  | _ -> nan

(* v[i] of an array, undefined (None) out of it or for other values *)
let nth v i = match v with
  | Array a when i >= 0 && i < Array.length a -> Some a.(i)
  | _ -> None

(* v.length of an array (other values: undefined, as NaN) *)
let length = function Array a -> float (Array.length a) | _ -> nan

let is_array = function Array _ -> true | _ -> false

(* `${v}`: as a template prints a value *)
let rec text ?(in_array = false) v = match v with
  | Num f -> Js.num_str f
  | Bool b -> string_of_bool b
  | Null -> if in_array then "" else "null"
  | Name _ | Str _ | Dict _ | Ref _ | Op _ -> "[object Object]"
  | Array a -> String.concat "," (List.map (text ~in_array:true) (Array.to_list a))
  | Dict_end | Array_end -> Js_error.throw ~name:(Jstr.v "TypeError") (Jstr.v "Cannot convert a Symbol value to a string")
