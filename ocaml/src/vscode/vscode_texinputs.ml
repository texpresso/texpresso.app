(* The directories where the extension looks up the files the engine asks
   for (vscode_extension.ml, provide), after the folder: those of TEXINPUTS,
   as kpathsea reads it, from the setting texpresso.texinputs or else the
   environment LaTeX Workshop gives its tools (latex-workshop.latex.tools,
   env.TEXINPUTS). The directories are read through VS Code's file system
   (a web extension has no other): listed once, until a file is created or
   deleted there. *)

module A = Vscode_api

(* An entry of the path: a directory (below it too with //), or the default
   path (an empty entry: the distribution) *)
type entry = Default | Dir of { uri : A.uri; recursive : bool; text : string }

(* ---------------------------------------------------------------- *)
(* The listings of directories: their files and subdirectories *)

let listings : (string list * string list) Fut.t Js.Strings.t = Js.Strings.create 16

let listing uri =
  let key = A.uri_key uri in
  match Js.Strings.find_opt listings key with
  | Some l -> l
  | None ->
    let l = Fut.map (fun entries ->
        List.filter_map (fun (name, kind) -> if kind land 1 <> 0 then Some name else None) entries,
        List.filter_map (fun (name, kind) -> if kind land 2 <> 0 then Some name else None) entries)
        (A.read_directory uri) in
    Js.Strings.replace listings key l;
    l

(* The directories below a directory (with it, first), breadth first, as a
   kpathsea // entry searches them: 2000 at most *)
let trees : A.uri list Fut.t Js.Strings.t = Js.Strings.create 4
let max_dirs = 2000
let tree uri =
  let key = A.uri_key uri in
  match Js.Strings.find_opt trees key with
  | Some t -> t
  | None ->
    let rec go acc count = function
      | [] -> Fut.return (List.rev acc)
      | _ when count >= max_dirs -> Fut.return (List.rev acc)
      | dir :: rest ->
        Fut.bind (listing dir) (fun (_, subdirs) ->
            let subdirs = List.filter (fun d -> d <> "" && d.[0] <> '.') subdirs in
            go (dir :: acc) (count + 1) (rest @ List.map (A.join dir) subdirs)) in
    let t = go [] 0 [ uri ] in
    Js.Strings.replace trees key t;
    t

(* A file or directory created or deleted: the listings of its directory,
   the trees with it, read again *)
let forget uri =
  let dir = A.join uri ".." in
  Js.Strings.remove listings (A.uri_key dir);
  let k = A.uri_key uri in
  Js.Strings.filter_map_inplace (fun root t ->
      if String.starts_with ~prefix:(root ^ "/") k || String.equal root k then None else Some t) trees

let reset () = Js.Strings.reset listings; Js.Strings.reset trees

let split_path path =
  match String.rindex_opt path '/' with
  | Some i -> String.sub path 0 i, String.sub path (i + 1) (String.length path - i - 1)
  | None -> "", path

(* The file of a relative path in a directory, if there *)
let in_dir dir path =
  let sub, name = split_path path in
  let d = if sub = "" then dir else A.join dir sub in
  Fut.map (fun (files, _) -> if List.exists (String.equal name) files then Some (A.join d name) else None) (listing d)

(* The file of a relative path in an entry: in its directory, or one below
   it for // *)
let find entry path =
  match entry with
  | Default -> Fut.return None
  | Dir { uri; recursive = false; _ } -> in_dir uri path
  | Dir { uri; recursive = true; _ } ->
    Fut.bind (tree uri) (fun dirs ->
        let rec go = function
          | [] -> Fut.return None
          | d :: rest -> Fut.bind (in_dir d path) (function Some u -> Fut.return (Some u) | None -> go rest) in
        go dirs)

(* ---------------------------------------------------------------- *)
(* The entries *)

(* Windows: entries separated by ';' (a ':' follows the drive) *)
let windows s =
  String.contains s ';' || String.contains s '\\'
  || (String.length s >= 2 && s.[1] = ':' && (match s.[0] with 'A' .. 'Z' | 'a' .. 'z' -> true | _ -> false))
let split s = String.split_on_char (if windows s then ';' else ':') s

(* The texts of the entries: the setting (a list, or a string as
   TEXINPUTS), else the TEXINPUTS of the first tool of LaTeX Workshop with
   one; where they come from *)
let texts () =
  let setting = A.config_json ~section:"texpresso" "texinputs" in
  let strings v = List.filter_map (fun x -> Option.map Jstr.to_string (Json_value.string x)) (Json_value.to_list v) in
  if Json_value.is_array setting && Json_value.length setting > 0 then strings setting, "texpresso.texinputs"
  else match Json_value.string setting with
    | Some s when not (Jstr.is_empty s) -> split (Jstr.to_string s), "texpresso.texinputs"
    | _ ->
      let tools = A.config_json ~section:"latex-workshop" "latex.tools" in
      let from_tool t = Option.map Jstr.to_string (Json_value.string (Json_value.field (Json_value.field t "env") "TEXINPUTS")) in
      match List.find_map from_tool (if Json_value.is_array tools then Json_value.to_list tools else []) with
      | Some s when s <> "" -> split s, "latex-workshop.latex.tools"
      | _ -> [], ""

let replace_all ~sub ~by s =
  let n = String.length sub in
  let b = Buffer.create (String.length s) in
  let i = ref 0 in
  while !i < String.length s do
    if !i + n <= String.length s && String.sub s !i n = sub then (Buffer.add_string b by; i := !i + n)
    else (Buffer.add_char b s.[!i]; incr i)
  done;
  Buffer.contents b

(* The home directory, from the folder's path (a web extension has no
   environment): /home/NAME, /Users/NAME, C:/Users/NAME, /root *)
let home folder_path =
  match String.split_on_char '/' folder_path with
  | "" :: ("home" | "Users" as top) :: name :: _ when name <> "" -> Some (Printf.sprintf "/%s/%s" top name)
  | "" :: drive :: "Users" :: name :: _ when String.length drive = 2 && drive.[1] = ':' && name <> "" ->
    Some (Printf.sprintf "/%s/Users/%s" drive name)
  | "" :: "root" :: _ -> Some "/root"
  | _ -> None

(* A path with its . and .. resolved *)
let normalize path =
  let absolute = String.length path > 0 && path.[0] = '/' in
  let parts = List.fold_left (fun acc p ->
      match p, acc with
      | ("" | "."), _ -> acc
      | "..", x :: rest when x <> ".." -> rest
      | "..", [] when absolute -> []
      | p, _ -> p :: acc) [] (String.split_on_char '/' path) in
  (if absolute then "/" else "") ^ String.concat "/" (List.rev parts)

(* An entry: placeholders of LaTeX Workshop and VS Code replaced (%DIR%,
   %WORKSPACE_FOLDER%...), ~, // (recursive); relative to the directory of
   the main file. None: not understood (another variable) *)
let entry ~folder ~main_dir text =
  let t = String.trim text in
  if t = "" then Some Default
  else begin
    let dir = A.uri_path main_dir and ws = A.uri_path folder in
    let strip_slash p = if String.length p > 1 && p.[String.length p - 1] = '/' then String.sub p 0 (String.length p - 1) else p in
    let dir = strip_slash dir and ws = strip_slash ws in
    let t = String.map (function '\\' -> '/' | c -> c) t in
    (* (!! of kpathsea: only its ls-R; here, as any) *)
    let t = if String.starts_with ~prefix:"!!" t then String.sub t 2 (String.length t - 2) else t in
    let t = List.fold_left (fun t (sub, by) -> replace_all ~sub ~by t) t
        [ "%DIR%", dir; "%DIR_W32%", dir; "%OUTDIR%", dir; "%OUTDIR_W32%", dir; "${fileDirname}", dir;
          "%WORKSPACE_FOLDER%", ws; "${workspaceFolder}", ws; "${workspaceRoot}", ws ] in
    let t = if t = "~" || String.starts_with ~prefix:"~/" t then
        (match home ws with Some h -> Some (h ^ String.sub t 1 (String.length t - 1)) | None -> None)
      else Some t in
    match t with
    | None -> None
    | Some t when String.contains t '$' || String.contains t '%' -> None
    | Some t ->
      let recursive = String.length t >= 2 && String.ends_with ~suffix:"//" t in
      let rec trim p = if String.length p > 1 && p.[String.length p - 1] = '/' then trim (String.sub p 0 (String.length p - 1)) else p in
      let t = trim t in
      let drive = String.length t >= 2 && t.[1] = ':' in
      let uri =
        if drive then A.with_path folder (normalize ("/" ^ t))
        else if String.length t > 0 && t.[0] = '/' then A.with_path folder (normalize t)
        else A.with_path main_dir (normalize (A.uri_path main_dir ^ "/" ^ t)) in
      Some (Dir { uri; recursive; text })
  end

(* The entries of the settings, for a main file in a folder; the default
   entry at the end when there is none (kpathsea would not search the
   distribution: here, it is there anyway); the texts not understood *)
let entries ~folder ~main_dir =
  let texts, source = texts () in
  let parsed = List.map (fun t -> t, entry ~folder ~main_dir t) texts in
  let entries = List.filter_map snd parsed in
  let entries = if List.exists (function Default -> true | Dir _ -> false) entries then entries else entries @ [ Default ] in
  entries, source, List.filter_map (fun (t, e) -> if Option.is_none e then Some t else None) parsed

let describe entries =
  String.concat ", " (List.map (function
      | Default -> "(the distribution)"
      | Dir { uri; recursive; _ } -> A.uri_path uri ^ if recursive then "//" else "") entries)
