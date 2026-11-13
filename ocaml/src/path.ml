(* (see path.mli) *)

let v = Jstr.v
let slash = v "/"

let split path = Jstr.cuts ~sep:slash path
let join parts = Jstr.concat ~sep:slash parts
let basename path = Jstr.slice ~start:(Js.last_index_of path slash + 1) path
let dirname path = let i = Js.last_index_of path slash in if i >= 0 then Jstr.slice ~stop:i path else Jstr.empty
let dirs path = let parts = split path in List.filteri (fun i _ -> i < List.length parts - 1) parts
let in_dir dir path = Jstr.is_empty dir || Jstr.starts_with ~prefix:(Jstr.append dir slash) path
let in_folder dir name = if Jstr.is_empty dir then name else Jstr.concat [ dir; slash; name ]

let extension_re = Js.re {|\.([^./]+)$|}
let extension path =
  match Js.exec extension_re path with
  | Some r -> Js.Str.lower (Option.get (Js.group r 1))
  | None -> Jstr.empty

let stem ?(ext = v ".tex") path =
  let name = basename path in
  if Jstr.ends_with ~suffix:ext name then Jstr.slice ~stop:(Jstr.length name - Jstr.length ext) name else name

let slashes = Js.re ~flags:"g" {|^\/+|\/+$|}
let trim_slashes path = Js.replace slashes ~by:"" path

let normalize path =
  let parts = split (Jstr.concat ~sep:slash (Jstr.cuts ~sep:(v "\\") path)) in
  let rec go acc = function
    | [] -> if List.is_empty acc then None else Some (join (List.rev acc))
    | part :: rest ->
      if Jstr.is_empty part || Js.Str.equal part (v ".") then go acc rest
      else if Js.Str.equal part (v "..") then None
      else go (part :: acc) rest in
  go [] parts
