(* Python literals (latex2pydata: ast.literal_eval of dicts and lists of
   strings), as objects of JavaScript: the data minted passes (see
   minted.ml). Text is in strings of JavaScript (Jstr.t, offsets in UTF-16
   units). *)

let v = Jstr.v
let len = Jstr.length
let ch = Js.char_at (* text[i], "" out of it *)
let slice = Jstr.slice

type value = Str of Jstr.t | List of value list | Dict of dict
and dict = {
  mutable items : (Jstr.t * value) list; (* in reverse order of insertion *)
  mutable code_at : int array option; (* the offsets in the text of the characters of
                                         the string "code" (-1: made by an escape) *)
}

let new_dict () = { items = []; code_at = None }
let find d k = List.find_map (fun (k', x) -> if Js.Str.equal k k' then Some x else None) d.items
let set d k x =
  if List.exists (fun (k', _) -> Js.Str.equal k k') d.items
  then d.items <- List.map (fun (k', y) -> k', if Js.Str.equal k k' then x else y) d.items
  else d.items <- (k, x) :: d.items

(* An array index: "0", "1"... below 2³² - 1 *)
let index k =
  let s = Jstr.to_string k in
  let n = String.length s in
  if n = 0 || n > 10 || (n > 1 && s.[0] = '0') || not (String.for_all (fun c -> c >= '0' && c <= '9') s)
  then None
  else let f = float_of_string s in if f < 4294967295. then Some f else None

(* Object.entries *)
let entries x =
  match x with
  | Dict d ->
    let items = List.rev d.items in
    let indices = List.filter_map (fun (k, x) -> Option.map (fun i -> i, (k, x)) (index k)) items in
    List.map snd (List.sort (fun (a, _) (b, _) -> compare a b) indices)
    @ List.filter (fun (k, _) -> Option.is_none (index k)) items
  | List l -> List.mapi (fun i x -> Jstr.of_int i, x) l
  | Str s -> List.init (len s) (fun i -> Jstr.of_int i, Str (ch s i))

(* String(x), and `${x}` *)
let rec to_string = function
  | Str s -> s
  | List l -> Jstr.concat ~sep:(v ",") (List.map to_string l)
  | Dict _ -> v "[object Object]"
let str = function Some x -> to_string x | None -> v "undefined"

(* a.k: the string, or None (also if not a string) *)
let get o k = match o with Dict d -> (match find d (v k) with Some (Str s) -> Some s | _ -> None) | _ -> None
(* o[k] when truthy (a string not empty) *)
let opt o k = match get o k with Some s when not (Jstr.is_empty s) -> Some s | _ -> None
let is o k s = match get o k with Some x -> Js.Str.equal x (v s) | None -> false
let field o k = match o with Dict d -> find d (v k) | _ -> None
let truthy = function Some (Str s) -> not (Jstr.is_empty s) | Some _ -> true | None -> false

(* JSON of a value *)
let rec to_json = function
  | Str s -> Json_value.of_jstr s
  | List l -> Json_value.array (List.map to_json l)
  | Dict d ->
    (* (keys set as strings of JavaScript: any text) *)
    Json_value.obj' (List.map (fun (k, x) -> k, to_json x) (entries (Dict d)))
(* \s of JavaScript *)
let is_space c =
  match c with
  | 0x09 | 0x0a | 0x0b | 0x0c | 0x0d | 0x20 | 0xa0 | 0x1680 | 0x2028 | 0x2029 | 0x202f | 0x205f
  | 0x3000 | 0xfeff -> true
  | c -> c >= 0x2000 && c <= 0x200a
let is_octal s = String.length (Jstr.to_string s) = 1 && let c = (Jstr.to_string s).[0] in c >= '0' && c <= '7'

exception Parse_error of string

(* origins: record the offsets of the strings "code" (code_at) *)
let parse_python ?(origins = false) text =
  let n = len text and i = ref 0 and at = ref None in
  let fail what = raise (Parse_error (Printf.sprintf "%s at offset %d" what !i)) in
  let c k = ch text k in
  let is k s = Js.Str.equal (c k) (v s) in
  let space () =
    let rec loop () =
      while !i < n && is_space (Js.char_code text !i) do incr i done;
      if is !i "#" then begin
        while !i < n && not (is !i "\n") do incr i done;
        loop ()
      end in
    loop () in
  let string () =
    let q = c !i in
    let triple = Js.starts_with_at text (Jstr.repeat 3 q) !i in
    let end_ = if triple then Jstr.repeat 3 q else q in
    i := !i + len end_;
    let parts = ref [] and slen = ref 0 and offsets = Dynarray.create () in
    let add s = parts := s :: !parts; slen := !slen + len s in
    let rec loop () =
      if !i >= n then fail "unterminated string";
      if Js.starts_with_at text end_ !i then (i := !i + len end_; Jstr.concat (List.rev !parts))
      else begin
        while Dynarray.length offsets < !slen do Dynarray.add_last offsets (-1) done;
        let x = c !i in
        incr i;
        if not (Js.Str.equal x (v "\\")) then begin
          if Js.Str.equal x (v "\n") && not triple then fail "newline in string";
          Dynarray.add_last offsets (!i - 1);
          add x
        end else begin
          let e = c !i in
          incr i;
          let hex k =
            let h = slice ~start:!i ~stop:(!i + k) text in
            i := !i + k;
            Js_string.from_code_point (Js.parse_int ~radix:16 h) in
          match Jstr.to_string e with
          | "\n" -> ()
          | "n" -> add (v "\n") | "t" -> add (v "\t") | "r" -> add (v "\r")
          | "a" -> add (v "\x07") | "b" -> add (v "\b") | "f" -> add (v "\x0c") | "v" -> add (v "\x0b")
          | "x" -> add (hex 2) | "u" -> add (hex 4) | "U" -> add (hex 8)
          | "\\" | "'" | "\"" -> add e
          | _ ->
            if is_octal e then begin
              let o = ref e in
              while len !o < 3 && is_octal (c !i) do o := Jstr.append !o (c !i); incr i done;
              add (Js_string.from_char_code (Js.parse_int ~radix:8 !o))
            end else add (Jstr.append (v "\\") e)
        end;
        loop ()
      end in
    let s = loop () in
    at := Some offsets;
    s in
  let rec value () =
    space ();
    let x = c !i in
    if Js.Str.equal x (v "\"") || Js.Str.equal x (v "'") then begin
      let s = ref (string ()) and offsets = Dynarray.copy (Option.get !at) in
      (* adjacent literals are concatenated *)
      space ();
      while is !i "\"" || is !i "'" do
        let t = string () in
        let a = Option.get !at in
        Dynarray.append offsets a;
        for _ = Dynarray.length a to len t - 1 do Dynarray.add_last offsets (-1) done;
        s := Jstr.append !s t;
        space ()
      done;
      while Dynarray.length offsets < len !s do Dynarray.add_last offsets (-1) done;
      at := Some offsets;
      Str !s
    end
    else if Js.Str.equal x (v "[") || Js.Str.equal x (v "{") then begin
      let list = Js.Str.equal x (v "[") in
      let close = if list then "]" else "}" in
      let items = ref [] and dict = new_dict () in
      incr i;
      let rec loop () =
        space ();
        if is !i close then (incr i; if list then List (List.rev !items) else Dict dict)
        else begin
          let k = value () in
          if not list then begin
            space ();
            if not (is !i ":") then (incr i; fail "expected :");
            incr i;
            at := None;
            let x = value () in
            set dict (to_string k) x;
            (match x, k, !at with
             | Str _, Str k, Some a when origins && Js.Str.equal k (v "code") -> dict.code_at <- Some (Dynarray.to_array a)
             | _ -> ())
          end else items := k :: !items;
          space ();
          if is !i "," then incr i
          else if not (is !i close) then fail ("expected , or " ^ close);
          loop ()
        end in
      loop ()
    end
    else fail "unexpected character" in
  let x = value () in
  space ();
  if !i < n then fail "trailing data";
  x

(* A request: the dict with its key paths (pyopt.lexer) made dicts, and the
   offsets in bytes in the text of the characters of its code (-1 for an
   escape) *)
type request = { d : value; code_at : int array option }

let load_data text =
  let raw = parse_python ~origins:true text in
  let bytes = lazy (Utf.byte_offsets text) in
  let expand obj =
    let d = new_dict () in
    List.iter (fun (k, v0) ->
        let x = if Js.Str.equal k (v "cachefiles") then
            (match v0 with Str s -> parse_python s | _ -> raise (Parse_error "cachefiles"))
          else v0 in
        let path = Jstr.cuts ~sep:(v ".") k in
        let rec walk loc = function
          | [last] -> set loc last x
          | p :: rest ->
            (match find loc p with
             | None -> let n = new_dict () in set loc p (Dict n); walk n rest
             | Some (Dict n) -> walk n rest
             | Some _ -> raise (Parse_error "key path through a value"))
          | [] -> () in
        walk d path)
      (entries obj);
    let code_at = match obj with
      | Dict { code_at = Some at; _ } ->
        let b = Lazy.force bytes in
        Some (Array.map (fun a -> if a < 0 then -1 else b.(a)) at)
      | _ -> None in
    { d = Dict d; code_at } in
  match raw with List l -> `Batch (List.map expand l) | x -> `One (expand x)
