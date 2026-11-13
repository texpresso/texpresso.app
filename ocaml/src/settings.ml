(* (see settings.mli) *)

module J = Json_value

let v = Jstr.v

(* The fields of an object in the order they came (as Object.assign keeps
   them), and those not known (or of another type) as they are *)
type fields = { mutable keys : Jstr.t list; mutable other : (Jstr.t * J.t) list }

let mem k l = List.exists (Js.Str.equal k) l
let add_key f k = if not (mem k f.keys) then f.keys <- f.keys @ [ k ]
let set_other f k x =
  add_key f k;
  if List.exists (fun (k', _) -> Js.Str.equal k k') f.other
  then f.other <- List.map (fun (k', y) -> k', if Js.Str.equal k k' then x else y) f.other
  else f.other <- f.other @ [ k, x ]
let typed f k = add_key f k; f.other <- List.filter (fun (k', _) -> not (Js.Str.equal k k')) f.other
let other f k = match List.find_opt (fun (k', _) -> Js.Str.equal k k') f.other with Some (_, x) -> x | None -> J.undefined

let bool x = if J.equal x (J.of_bool true) then Some true else if J.equal x (J.of_bool false) then Some false else None
let strings x = if J.is_array x then
    List.fold_right (fun x acc -> match acc, J.string x with Some l, Some s -> Some (s :: l) | _ -> None) (J.to_list x) (Some [])
  else None
let obj l = J.obj' l
let of_strings l = J.array (List.map J.of_jstr l)
let nullable f = function Some x -> f x | None -> J.null

type ai = {
  mutable enabled : bool option;
  mutable provider : Jstr.t option;
  mutable models : (Jstr.t * Jstr.t) list option;
  mutable url : Jstr.t option;
  mutable format : Jstr.t option;
  ai_fields : fields;
}

type spell = Spell_bool of bool | Spell_mode of Jstr.t

type t = {
  mutable cursor : bool option;
  mutable swap : bool option;
  mutable vim : bool option;
  mutable theme : Jstr.t option;
  mutable dark_pages : bool option;
  mutable crashes : bool option;
  mutable low_power : bool option;
  mutable open_ : Jstr.t list option;
  mutable ai : ai option;
  mutable predict : bool option;
  mutable justify : bool option;
  mutable spell : spell option;
  mutable spell_auto : bool option;
  mutable spell_langs : Jstr.t list option;
  fields : fields;
}

(* The ai object *)
let models_of x =
  if J.truthy x && not (J.is_array x) && not (J.is_string x) && not (J.is_number x) then
    List.fold_right (fun (k, x) acc -> match acc, J.string x with Some l, Some s -> Some ((k, s) :: l) | _ -> None)
      (List.map (fun k -> k, J.get' x k) (J.keys x)) (Some [])
  else None
let set_ai_field a k x =
  let f = a.ai_fields in
  let typed () = typed f k in
  match Jstr.to_string k, x with
  | "enabled", x when Option.is_some (bool x) -> typed (); a.enabled <- bool x
  | "provider", x when J.is_string x -> typed (); a.provider <- J.string x
  | "models", x when Option.is_some (models_of x) -> typed (); a.models <- models_of x
  | "url", x when J.is_string x -> typed (); a.url <- J.string x
  | "format", x when J.is_string x -> typed (); a.format <- J.string x
  | _ ->
    (match Jstr.to_string k with
     | "enabled" -> a.enabled <- None | "provider" -> a.provider <- None | "models" -> a.models <- None
     | "url" -> a.url <- None | "format" -> a.format <- None | _ -> ());
    set_other f k x
let ai_field a k =
  match Jstr.to_string k, a with
  | "enabled", { enabled = Some b; _ } -> J.of_bool b
  | "provider", { provider = Some p; _ } -> J.of_jstr p
  | "models", { models = Some l; _ } -> obj (List.map (fun (k, m) -> k, J.of_jstr m) l)
  | "url", { url = Some u; _ } -> J.of_jstr u
  | "format", { format = Some f; _ } -> J.of_jstr f
  | _ -> other a.ai_fields k
let encode_ai a = obj (List.map (fun k -> k, ai_field a k) a.ai_fields.keys)
let new_ai () = { enabled = None; provider = None; models = None; url = None; format = None;
                  ai_fields = { keys = []; other = [] } }
let decode_ai x =
  if J.truthy x && not (J.is_array x) && not (J.is_string x) && not (J.is_number x) then begin
    let a = new_ai () in
    List.iter (fun k -> set_ai_field a k (J.get' x k)) (J.keys x);
    Some a
  end else None

(* The settings *)
let clear t k = match Jstr.to_string k with
  | "cursor" -> t.cursor <- None | "swap" -> t.swap <- None | "vim" -> t.vim <- None | "theme" -> t.theme <- None
  | "darkPages" -> t.dark_pages <- None | "crashes" -> t.crashes <- None | "lowPower" -> t.low_power <- None
  | "open" -> t.open_ <- None | "ai" -> t.ai <- None | "predict" -> t.predict <- None | "justify" -> t.justify <- None | "spell" -> t.spell <- None
  | "spellAuto" -> t.spell_auto <- None | "spellLangs" -> t.spell_langs <- None | _ -> ()

let set_field t k x =
  let some_bool set = match bool x with Some b -> typed t.fields k; set (Some b); true | None -> false in
  let known = match Jstr.to_string k with
    | "cursor" when J.equal x J.null -> typed t.fields k; t.cursor <- None; true
    | "cursor" -> some_bool (fun b -> t.cursor <- b)
    | "swap" -> some_bool (fun b -> t.swap <- b)
    | "vim" -> some_bool (fun b -> t.vim <- b)
    | "darkPages" -> some_bool (fun b -> t.dark_pages <- b)
    | "crashes" -> some_bool (fun b -> t.crashes <- b)
    | "lowPower" -> some_bool (fun b -> t.low_power <- b)
    | "predict" -> some_bool (fun b -> t.predict <- b)
    | "justify" -> some_bool (fun b -> t.justify <- b)
    | "spellAuto" -> some_bool (fun b -> t.spell_auto <- b)
    | "theme" when J.is_string x -> typed t.fields k; t.theme <- J.string x; true
    | "spell" when J.is_string x -> typed t.fields k; t.spell <- Option.map (fun s -> Spell_mode s) (J.string x); true
    | "spell" -> (match bool x with Some b -> typed t.fields k; t.spell <- Some (Spell_bool b); true | None -> false)
    | "open" -> (match strings x with Some l -> typed t.fields k; t.open_ <- Some l; true | None -> false)
    | "spellLangs" -> (match strings x with Some l -> typed t.fields k; t.spell_langs <- Some l; true | None -> false)
    | "ai" -> (match decode_ai x with Some a -> typed t.fields k; t.ai <- Some a; true | None -> false)
    | _ -> false in
  if not known then begin clear t k; set_other t.fields k x end

let field t k =
  let b = J.of_bool in
  match Jstr.to_string k, t with
  | "cursor", { cursor; _ } when not (List.exists (fun (k', _) -> Js.Str.equal k k') t.fields.other) -> nullable b cursor
  | "swap", { swap = Some x; _ } | "vim", { vim = Some x; _ } | "darkPages", { dark_pages = Some x; _ }
  | "crashes", { crashes = Some x; _ } | "lowPower", { low_power = Some x; _ } | "predict", { predict = Some x; _ }
  | "justify", { justify = Some x; _ }
  | "spellAuto", { spell_auto = Some x; _ } -> b x
  | "theme", { theme = Some x; _ } -> J.of_jstr x
  | "spell", { spell = Some (Spell_bool x); _ } -> b x
  | "spell", { spell = Some (Spell_mode x); _ } -> J.of_jstr x
  | "open", { open_ = Some l; _ } | "spellLangs", { spell_langs = Some l; _ } -> of_strings l
  | "ai", { ai = Some a; _ } -> encode_ai a
  | _ -> other t.fields k

let encode t = obj (List.map (fun k -> k, field t k) t.fields.keys)

let create ~provider =
  let ai = new_ai () in
  ai.enabled <- Some false; ai.provider <- Some provider; ai.models <- Some [];
  ai.ai_fields.keys <- [ v "enabled"; v "provider"; v "models" ];
  { cursor = None; swap = Some false; vim = Some false; theme = Some (v "auto"); dark_pages = Some true;
    crashes = Some true; low_power = Some false; open_ = Some [ v "editor" ]; ai = Some ai;
    predict = None; justify = None; spell = None; spell_auto = None; spell_langs = None;
    fields = { keys = List.map v [ "cursor"; "swap"; "vim"; "theme"; "darkPages"; "crashes"; "lowPower"; "open"; "ai" ];
               other = [] } }

let key = "texpresso.settings"

let load ~provider =
  let t = create ~provider in
  (match Local_storage.get_item key with
   | Some s ->
     (match J.parse s with
      | Some saved when not (J.is_none saved) ->
        List.iter (fun k -> set_field t k (J.get' saved k)) (J.keys saved)
      | _ -> ())
   | None -> ());
  t

let save t = Local_storage.set_item key (J.stringify (encode t))

(* Setters: as o.k = x *)
let set t k f = typed t.fields (v k); f t
let set_cursor t b = set t "cursor" (fun t -> t.cursor <- Some b)
let set_predict t b = set t "predict" (fun t -> t.predict <- Some b)
let set_justify t b = set t "justify" (fun t -> t.justify <- Some b)
let set_swap t b = set t "swap" (fun t -> t.swap <- Some b)
let set_vim t b = set t "vim" (fun t -> t.vim <- Some b)
let set_spell t s = set t "spell" (fun t -> t.spell <- Some (Spell_mode s))
let set_spell_auto t b = set t "spellAuto" (fun t -> t.spell_auto <- Some b)
let set_spell_langs t l = set t "spellLangs" (fun t -> t.spell_langs <- Some l)
let set_crashes t b = set t "crashes" (fun t -> t.crashes <- Some b)
let set_low_power t b = set t "lowPower" (fun t -> t.low_power <- Some b)
let set_theme t s = set t "theme" (fun t -> t.theme <- Some s)
let set_dark_pages t b = set t "darkPages" (fun t -> t.dark_pages <- Some b)
let set_open t l = set t "open" (fun t -> t.open_ <- Some l)

let set_ai a k f = typed a.ai_fields (v k); f a
let set_ai_enabled a b = set_ai a "enabled" (fun a -> a.enabled <- Some b)
let set_ai_provider a p = set_ai a "provider" (fun a -> a.provider <- Some p)
let set_ai_models a l = set_ai a "models" (fun a -> a.models <- Some l)
let set_ai_url a u = set_ai a "url" (fun a -> a.url <- Some u)
let set_ai_format a f = set_ai a "format" (fun a -> a.format <- Some f)

let ai_or_new t = match t.ai with
  | Some a -> a
  | None -> let a = new_ai () in set t "ai" (fun t -> t.ai <- Some a); a

let ai_json = function Some a -> encode_ai a | None -> J.undefined

let live t = J.live ~keys:(fun () -> t.fields.keys) ~get:(field t) ~set:(set_field t)
