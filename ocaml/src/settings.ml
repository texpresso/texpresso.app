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
  mutable passes : Jstr.t option;
  mutable open_ : Jstr.t list option;
  mutable ai : ai option;
  mutable predict : bool option;
  mutable justify : bool option;
  mutable spell : spell option;
  mutable spell_auto : bool option;
  mutable spell_pages : bool option;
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

(* The settings: a key per field, its name in the JSON (and that of its
   control in the dialog), its default for those who read it, its JSON
   (nullable: null is a value, None, written null) and its place *)
type 'a key = {
  name : string;
  default : 'a option;
  nullable : bool;
  decode : J.t -> 'a option;
  encode : 'a -> J.t;
  get : t -> 'a option;
  put : t -> 'a option -> unit;
}
type any = Any : 'a key -> any

let key ?default ?(nullable = false) name decode encode get put = { name; default; nullable; decode; encode; get; put }
let flag name default get put = key ~default name bool J.of_bool get put
let string = function x when J.is_string x -> J.string x | _ -> None

let cursor = flag "cursor" true (fun t -> t.cursor) (fun t x -> t.cursor <- x)
let cursor = { cursor with nullable = true }
let predict = flag "predict" true (fun t -> t.predict) (fun t x -> t.predict <- x)
let justify = flag "justify" true (fun t -> t.justify) (fun t x -> t.justify <- x)
let swap = flag "swap" false (fun t -> t.swap) (fun t x -> t.swap <- x)
let vim = flag "vim" false (fun t -> t.vim) (fun t x -> t.vim <- x)
let dark_pages = flag "darkPages" false (fun t -> t.dark_pages) (fun t x -> t.dark_pages <- x)
let crashes = flag "crashes" false (fun t -> t.crashes) (fun t x -> t.crashes <- x)
let low_power = flag "lowPower" false (fun t -> t.low_power) (fun t x -> t.low_power <- x)
let spell_auto = flag "spellAuto" true (fun t -> t.spell_auto) (fun t x -> t.spell_auto <- x)
let spell_pages = flag "spellPages" true (fun t -> t.spell_pages) (fun t x -> t.spell_pages <- x)
(* When the passes run by themselves: "once" (when the project opens),
   "bibliography" (and when it changes), "idle" (whenever typing pauses) *)
let passes = key ~default:(v "bibliography") "passes" string J.of_jstr (fun t -> t.passes) (fun t x -> t.passes <- x)
let theme = key ~default:(v "auto") "theme" string J.of_jstr (fun t -> t.theme) (fun t x -> t.theme <- x)
let open_ = key ~default:[] "open" strings of_strings (fun t -> t.open_) (fun t x -> t.open_ <- x)
let spell_langs = key ~default:[] "spellLangs" strings of_strings (fun t -> t.spell_langs) (fun t x -> t.spell_langs <- x)
let spell_key =
  key "spell"
    (fun x -> if J.is_string x then Option.map (fun s -> Spell_mode s) (J.string x)
      else Option.map (fun b -> Spell_bool b) (bool x))
    (function Spell_bool b -> J.of_bool b | Spell_mode m -> J.of_jstr m)
    (fun t -> t.spell) (fun t x -> t.spell <- x)
let ai_key = key "ai" decode_ai encode_ai (fun t -> t.ai) (fun t x -> t.ai <- x)

let keys = [ Any cursor; Any swap; Any vim; Any theme; Any dark_pages; Any crashes; Any low_power; Any passes; Any open_;
             Any ai_key; Any predict; Any justify; Any spell_key; Any spell_auto; Any spell_pages; Any spell_langs ]
let find_key k = List.find_opt (fun (Any key) -> String.equal key.name (Jstr.to_string k)) keys

(* As o.k = x: a value of another type is kept as it is, the field None *)
let set_field t k x =
  match find_key k with
  | Some (Any key) when key.nullable && J.equal x J.null -> typed t.fields k; key.put t None
  | Some (Any key) ->
    (match key.decode x with
     | Some a -> typed t.fields k; key.put t (Some a)
     | None -> key.put t None; set_other t.fields k x)
  | None -> set_other t.fields k x

let field t k =
  if List.exists (fun (k', _) -> Js.Str.equal k k') t.fields.other then other t.fields k
  else match find_key k with
    | Some (Any key) ->
      (match key.get t with Some x -> key.encode x | None -> if key.nullable then J.null else J.undefined)
    | None -> J.undefined

let encode t = obj (List.map (fun k -> k, field t k) t.fields.keys)

let create ~provider =
  let ai = new_ai () in
  ai.enabled <- Some false; ai.provider <- Some provider; ai.models <- Some [];
  ai.ai_fields.keys <- [ v "enabled"; v "provider"; v "models" ];
  { cursor = None; swap = Some false; vim = Some false; theme = Some (v "auto"); dark_pages = Some true;
    crashes = Some true; low_power = Some false; passes = None; open_ = Some [ v "editor" ]; ai = Some ai;
    predict = None; justify = None; spell = None; spell_auto = None; spell_pages = None; spell_langs = None;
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

(* As o.k = x *)
let set t key x = typed t.fields (v key.name); key.put t (Some x)
let find t key = key.get t
let get t key = match key.get t, key.default with Some x, _ | None, Some x -> x | None, None -> invalid_arg key.name
let name key = key.name
let spell t = t.spell
let set_spell t s = set t spell_key (Spell_mode s)
let ai t = t.ai

let set_ai a k f = typed a.ai_fields (v k); f a
let set_ai_enabled a b = set_ai a "enabled" (fun a -> a.enabled <- Some b)
let set_ai_provider a p = set_ai a "provider" (fun a -> a.provider <- Some p)
let set_ai_models a l = set_ai a "models" (fun a -> a.models <- Some l)
let set_ai_url a u = set_ai a "url" (fun a -> a.url <- Some u)
let set_ai_format a f = set_ai a "format" (fun a -> a.format <- Some f)

let ai_or_new t = match t.ai with
  | Some a -> a
  | None -> let a = new_ai () in set t ai_key a; a

let ai_json = function Some a -> encode_ai a | None -> J.undefined

let live t = J.live ~keys:(fun () -> t.fields.keys) ~get:(field t) ~set:(set_field t)
