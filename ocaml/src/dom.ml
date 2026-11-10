(* What the modules of the interface do with the DOM that Brr does not say
   in a word: elements with a class and a text, queries, inline styles,
   rectangles, the storage of the browser *)

open Brr

let jv = El.to_jv

(* document.createElement(tag), its class and text (textContent) *)
let el ?cls ?text tag =
  let e = El.v (Jstr.v tag) [] in
  Option.iter (fun c -> Jv.set (jv e) "className" (Jv.of_string c)) cls;
  Option.iter (fun t -> Jv.set (jv e) "textContent" (Jv.of_jstr t)) text;
  e

let set_text e t = Jv.set (jv e) "textContent" (Jv.of_jstr t)
let set_prop e k v = Jv.set (jv e) k v
let get_prop e k = Jv.get (jv e) k

(* querySelector, querySelectorAll (in the order of the document) *)
let query root sel = El.find_first_by_selector ~root (Jstr.v sel)
let query_all root sel = List.rev (El.fold_find_by_selector ~root List.cons (Jstr.v sel) [])
let closest e sel = Jv.to_option El.of_jv (Jv.call (jv e) "closest" [| Jv.of_string sel |])

(* el.dataset[k] *)
let data e k = Jv.to_option Jv.to_jstr (Jv.get (Jv.get (jv e) "dataset") k)

(* el.style[prop] = value *)
let style e prop value = Jv.set (Jv.get (jv e) "style") prop (Jv.of_string value)
let px x = Js.num_str x ^ "px"

type rect = { left : float; top : float; right : float; bottom : float; width : float; height : float }

let rect e =
  let r = Jv.call (jv e) "getBoundingClientRect" [||] in
  let f k = Jv.to_float (Jv.get r k) in
  { left = f "left"; top = f "top"; right = f "right"; bottom = f "bottom"; width = f "width"; height = f "height" }

let inner_width () = Jv.to_float (Jv.get Jv.global "innerWidth")
let inner_height () = Jv.to_float (Jv.get Jv.global "innerHeight")

(* el.addEventListener(type, f): its key, for Ev.unlisten *)
let on ?opts e ev f = Ev.listen ?opts ev f (El.as_target e)
let on' ?opts e ev f = ignore (on ?opts e ev f)

(* The target of an event, as an element (or None) *)
let target e = let t = Jv.repr (Ev.target e) in if Jv.is_none (Jv.get t "closest") then None else Some (El.of_jv t)

(* localStorage: None when blocked or missing *)
let storage () = Jv.get Jv.global "localStorage"
let get_item k = try Jv.to_option Jv.to_jstr (Jv.call (storage ()) "getItem" [| Jv.of_string k |]) with Jv.Error _ -> None
let set_item k v = try ignore (Jv.call (storage ()) "setItem" [| Jv.of_string k; Jv.of_jstr v |]) with Jv.Error _ -> ()

let json = Jv.get Jv.global "JSON"
(* JSON.parse(localStorage[k]) ?? fallback, the fallback when it fails *)
let load k fallback =
  try match get_item k with
    | None -> fallback
    | Some s -> let v = Jv.call json "parse" [| Jv.of_jstr s |] in if Jv.is_none v then fallback else v
  with Jv.Error _ -> fallback
let save k v = try set_item k (Jv.to_jstr (Jv.call json "stringify" [| v |])) with Jv.Error _ -> ()

(* Events Brr does not name *)
let submit = Ev.Type.void (Jstr.v "submit")
