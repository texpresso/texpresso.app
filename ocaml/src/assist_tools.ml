(* The tools of AI assistance (agent.js): the files of the project, read and
   changed (each change under the user's review, review.ml), the problems
   and the log of the last run, waiting for TeX, and where the user is (the
   cursor, the selection, the page and the slide). No network, no shell:
   the text of a document may carry instructions, so the model only touches
   the project.

     Assist_tools.tools app → the tools of the agent
     app.files ()        the files: path, size, text (a text file)
     app.main ()         the main file
     app.text path       the text of a file as edited, or None
     app.problems ()     severity, file, line, column, message
     app.log ()          the TeX log of the last run
     app.status ()       compiling, compiled or failed
     app.edit path changes_of → the lines changed (from, to), once made
                         (when the user does not type): changes_of text →
                         the changes (from, to, insert), offsets in the text then
     app.create path text → the path made, once made (as edit)
     app.compiled ()     determined once TeX is done with the text as it is
     app.pages           the pages of the output (from 0; sizes and places in bp)
     app.bundle          the files of TeX Live: text name, names ()
     app.where ()        see where_text

   The input of a tool is the JSON the model gives (Jv.t), read as the
   JavaScript did (`| 0`, truthiness); the paths it names are given to the
   app as they are. A tool fails with an Error, whose message the model
   reads. An edit that is not an object is taken as an empty one.

   (A port of ui/assist-tools.js.) *)

let max_lines = 1500 and max_chars = 60000
(* The width of the images of the pages, in px: their coordinates are those
   of source_at and place_of; a region at most zoom times as wide *)
let page_px = 1000 and zoom = 3

let v = Jstr.v
let cat = Jstr.concat ?sep:None
let len = Js.Str.length
let fail parts = Jv.throw (cat parts)
(* String(x), `${x}` *)
let str x = Jv.to_jstr (Jv.apply (Jv.get Jv.global "String") [| x |])
let num n = v (Js.num_str n)
let int n = v (string_of_int n)
let lines_of text = Jstr.cuts ~sep:(v "\n") text

(* Lines numbered as in the editor, from line from *)
let numbered lines from =
  Jstr.concat ~sep:(v "\n") (List.mapi (fun i l -> cat [ Jstr.pad_start 5 (int (from + i)); v "  "; l ]) lines)

type change = { from : int; to_ : int; insert : Jstr.t }

let numbered_re = Js.re {|^ *\d+  |}
let numbers_re = Js.re ~flags:"gm" {|^ *\d+  |}
let word_re = Js.re ~flags:"u" {|[\p{L}\p{N}_]|}
let spaces_re = Js.re {|\s+|}
let special_re = Js.re ~flags:"g" {|[.*+?^${}()|[\]\\]|}

(* A pattern of a text, any spaces and line breaks for its spaces *)
let spaces_aside old =
  Brr.Regexp.create ~flags:(v "g")
    (Jstr.concat ~sep:(v {|\s+|}) (Array.to_list (Array.map (Js.replace special_re ~by:{|\$&|})
                                                   (Js.split spaces_re (Jstr.trim old)))))

let includes text s = Js.Str.index_of text s 0 >= 0

(* Where a text not found stops matching: its longest beginning found *)
let mismatch text old =
  let lo = ref 0 and hi = ref (len old) in
  while !lo < !hi do
    let mid = (!lo + !hi + 1) asr 1 in
    if includes text (Js.Str.slice old 0 mid) then lo := mid else hi := mid - 1
  done;
  if !lo < 10 then v "Not even its beginning is."
  else begin
    let at = Js.Str.index_of text (Js.Str.slice old 0 !lo) 0 + !lo in
    let show t = Jv.to_jstr (Jv.call (Jv.get Jv.global "JSON") "stringify" [| Jv.of_jstr (Js.Str.slice t 0 60) |]) in
    cat [ v "Its first "; int !lo; v " characters are, at line "; int (List.length (lines_of (Js.Str.slice text 0 at)));
          v "; then the file has "; show (Js.Str.slice_from text at); v " where old_text has ";
          show (Js.Str.slice_from old !lo); v "." ]
  end

(* The changes of edit_file, as offsets: each old text found once, the words
   common to the start and the end of the old and the new text left as they
   are *)
let changes_of path text edits =
  if not (Jv.is_array edits) || Jv.Jarray.length edits = 0 then fail [ v "No edits." ];
  let path = str path in
  let changes = List.mapi (fun i e ->
      let n = int (i + 1) in
      let field k = if Jv.is_none e then Jv.undefined else Jv.get e k in
      let old = field "old_text" and now = field "new_text" in
      if Jv.typeof old <> v "string" || Jv.typeof now <> v "string" then
        fail [ v "Edit "; n; v ": old_text and new_text are strings." ];
      let old = ref (Jv.to_jstr old) and now = ref (Jv.to_jstr now) in
      let at =
        if Jstr.is_empty !old then begin
          if not (Jstr.is_empty text) then fail [ v "Edit "; n; v ": an empty old_text is only for an empty file." ];
          0
        end else begin
          (* (not found as is: the numbers of read_file's lines copied too?) *)
          let numbered t = List.for_all (Js.test numbered_re) (lines_of t) in
          if not (includes text !old) && numbered !old then begin
            old := Js.replace numbers_re ~by:"" !old;
            if numbered !now then now := Js.replace numbers_re ~by:"" !now
          end;
          let more = [ v "Edit "; n; v ": old_text is in "; path; v " more than once: include more of the text around it." ] in
          let at = Js.Str.index_of text !old 0 in
          if at >= 0 && Js.Str.index_of text !old (at + 1) >= 0 then fail more;
          if at >= 0 then at
          else begin
            (* Else the same words, the spaces and line breaks aside *)
            match Js.match_all (spaces_aside !old) text with
            | [| m |] -> old := Brr.Regexp.Result.match' m; Brr.Regexp.Result.start_index m
            | [||] -> fail [ v "Edit "; n; v ": old_text is not in "; path; v ". "; mismatch text !old;
                             v " Copy the text exactly (read_file again: the file may have changed)." ]
            | _ -> fail more
          end
        end in
      let old = !old and now = !now in
      let lo = len old and ln = len now in
      let c s i = Js.Str.code_at s i in
      let p = ref 0 and q = ref 0 in
      while !p < lo && !p < ln && c old !p = c now !p do incr p done;
      while !q < lo - !p && !q < ln - !p && c old (lo - 1 - !q) = c now (ln - 1 - !q) do incr q done;
      (* (whole words: "Every" → "Each" rather than "very" → "ach") *)
      let word s i = i >= 0 && i < len s && Js.test word_re (Js.Str.char_at s i) in
      while !p > 0 && word old (!p - 1) && (word old !p || word now !p) do decr p done;
      while !q > 0 && word old (lo - !q) && (word old (lo - !q - 1) || word now (ln - !q - 1)) do decr q done;
      { from = at + !p; to_ = at + lo - !q; insert = Js.Str.slice now !p (ln - !q) })
      (Jv.to_list Fun.id edits) in
  let changes = List.stable_sort (fun a b -> compare a.from b.from) changes in
  ignore (List.fold_left (fun prev c ->
      (match prev with Some p when c.from < p.to_ -> fail [ v "Two edits overlap: make them one." ] | _ -> ());
      Some c) None changes);
  List.filter (fun c -> c.to_ > c.from || not (Jstr.is_empty c.insert)) changes

(* Lines of a text: a range, or those matching a pattern (with some after) *)
let lines_in name text ?(from_line = Jv.undefined) ?(to_line = Jv.undefined) ?(pattern = Jv.undefined) ?(after = 3.) () =
  let lines = Array.of_list (lines_of text) in
  let n = Array.length lines in
  if Js.truthy pattern then begin
    let re = Brr.Regexp.of_jv (Jv.new' (Jv.get Jv.global "RegExp") [| pattern |]) in
    let shown = Array.make n false and any = ref false in
    Array.iteri (fun i l ->
        if Js.test re l then
          let j = ref i in
          while float !j <= float i +. after && !j < n do shown.(!j) <- true; any := true; incr j done)
      lines;
    if not !any then cat [ name; v ": no line matches." ]
    else begin
      let out = ref [] and previous = ref (-2) and count = ref 0 in
      Array.iteri (fun i s ->
          if s && !count < max_lines then begin
            incr count;
            if i <> !previous + 1 then out := v "   …" :: !out;
            out := cat [ Jstr.pad_start 5 (int (i + 1)); v "  "; lines.(i) ] :: !out;
            previous := i
          end)
        shown;
      cat [ name; v ": "; int n; v " lines\n"; Jstr.concat ~sep:(v "\n") (List.rev !out) ]
    end
  end else begin
    let from = max 1 (match Js.to_int32 from_line with 0 -> 1 | f -> f) in
    let to_ = min n (min (if Js.truthy to_line then Js.to_int32 to_line else n) (from + max_lines - 1)) in
    (* (lines.slice(from - 1, to): a negative end from the end) *)
    let stop = if to_ < 0 then max 0 (n + to_) else to_ in
    let start = min n (from - 1) in
    let out = ref (Array.to_list (Array.sub lines start (max 0 (stop - start)))) in
    (* (long lines too) *)
    while List.length !out > 1 && len (Jstr.concat ~sep:(v "\n") !out) > max_chars do
      let k = (List.length !out + 1) / 2 in
      out := List.filteri (fun i _ -> i < k) !out
    done;
    let to_ = from + List.length !out - 1 in
    cat [ name; v ": lines "; int from; v "–"; int to_; v " of "; int n; v "\n"; numbered !out from;
          (if to_ < n && not (Js.truthy to_line)
           then cat [ v "\n["; int (n - to_); v " more lines: read from line "; int (to_ + 1); v "]" ] else Jstr.empty) ]
  end

(* ---------------------------------------------------------------
   The application *)

type file = { path : Jstr.t; size : int; text : bool }
type problem = { severity : Jstr.t; file : Jstr.t option; line : int option; message : Jstr.t }
type image = { media_type : Jstr.t; data : Jstr.t }
type rect = { x0 : float; y0 : float; x1 : float; y1 : float }
type source = { source_path : Jstr.t; line : int; column : int }

(* Where the user is (pages and slides from 1; cursor_pages None: unknown) *)
type place = { line : int; column : int }
type frame = { number : int; title : Jstr.t option; from : int; to_ : int }
type slides = { frame : frame option; slide : int option; slide_window : int option }
type where = {
  file : Jstr.t option;
  cursor : place;
  selection : (place * place * Jstr.t) option;
  cursor_pages : int list option;
  preview : int * int list * int; (* the page shown, those on screen, how many *)
  slides : slides option;
}

type pages = {
  count : unit -> int;
  size : int -> (float * float) Fut.or_error;
  image : int -> int -> float array option -> image Fut.or_error;
  source_at : int -> float -> float -> [ `No_tags | `Nothing | `Found of source ] Fut.or_error;
  places_of : Jv.t -> Jv.t -> (int * rect list) list option Fut.or_error;
}

type app = {
  files : unit -> file list;
  main : unit -> Jstr.t option;
  text : Jv.t -> Jstr.t option;
  problems : unit -> problem list;
  log : unit -> Jstr.t;
  status : unit -> Jstr.t;
  edit : Jv.t -> (Jstr.t -> change list) -> (int * int) list Fut.or_error;
  create : Jv.t -> Jstr.t -> Jstr.t Fut.or_error;
  compiled : unit -> unit Fut.or_error;
  where : unit -> where;
  pages : pages;
  bundle_text : Jv.t -> Jstr.t option Fut.or_error;
  bundle_names : unit -> Jstr.t list Fut.or_error;
}

(* 3, 4, 5, 9 → "3–5, 9" *)
let list numbers =
  let rec go = function
    | [] -> []
    | a :: rest ->
      let rec run last = function b :: r when b = last + 1 -> run b r | r -> last, r in
      let last, rest = run a rest in
      (if last > a then cat [ int a; v "–"; int last ] else int a) :: go rest in
  Jstr.concat ~sep:(v ", ") (go numbers)

(* Where the user is, as text (also sent with each message of the user) *)
let where_text w =
  let out = Dynarray.create () in
  let add parts = Dynarray.add_last out (cat parts) in
  (match w.file with
   | Some file ->
     add [ v "Editor: "; file; v ", cursor at line "; int w.cursor.line; v ", column "; int w.cursor.column; v "." ];
     Option.iter (fun ((from : place), (to_ : place), text) ->
         add [ v "Selection: line "; int from.line; v ":"; int from.column; v " to "; int to_.line; v ":"; int to_.column;
               v ":\n\"\"\"\n"; text; v "\n\"\"\"" ]) w.selection;
     Option.iter (fun pages ->
         add (if pages <> [] then [ v "The cursor's line is on page "; list pages; v " of the output." ]
              else [ v "The cursor's line is on no page of the output (not typeset, or not yet)." ])) w.cursor_pages
   | None -> add [ v "Editor: no text file open." ]);
  let page, on_screen, count = w.preview in
  if count <> 0 then
    add [ v "Preview: page "; int page; v " of "; int count; v " shown";
          (if List.length on_screen > 1 then cat [ v " (on screen: "; list on_screen; v ")" ] else Jstr.empty); v "." ]
  else add [ v "Preview: no pages yet." ];
  Option.iter (fun { frame; slide; slide_window } ->
      add [ v "The document is slides (beamer): a page is a slide.";
            (match frame with
             | Some f -> cat [ v " The cursor is in frame "; int f.number;
                               (match f.title with Some t -> cat [ v " \""; t; v "\"" ] | None -> Jstr.empty);
                               v " (lines "; int f.from; v "–"; int f.to_; v ")" ]
             | None -> Jstr.empty);
            (match slide with
             | Some s -> cat [ v (if frame <> None then ", " else " The cursor is "); v "on slide "; int s; v "." ]
             | None -> if frame <> None then v "." else Jstr.empty);
            (match slide_window with Some s -> cat [ v " The slide window shows slide "; int s; v "." ] | None -> Jstr.empty) ])
    w.slides;
  Jstr.concat ~sep:(v "\n") (Dynarray.to_list out)

(* ---------------------------------------------------------------
   The tools *)

type output = Text of Jstr.t | Text_images of Jstr.t * image list

type tool = {
  name : string;
  description : string;
  input_schema : string; (* JSON *)
  run : Jv.t -> output Fut.or_error;
}

(* (an exception of the run: its error, also in the continuations) *)
let guard f = try f () with Jv.Error e -> Fut.return (Error e)
let ( let* ) f k = Fut.bind f (function Ok x -> guard (fun () -> k x) | Error e -> Fut.return (Error e))
let text t = Fut.return (Ok (Text t))

(* A page number of the model (from 1), checked → the index *)
let page_index app page =
  let count = app.pages.count () in
  if count = 0 then fail [ v "The document has no pages yet." ];
  let p = Jv.to_float (Jv.apply (Jv.get Jv.global "Number") [| page |]) in
  if Jv.typeof page <> v "number" || not (Float.is_integer p) || p < 1. || p > float count then
    fail [ v "No page "; str page; v ": the document has "; int count; v "." ];
  int_of_float p - 1

let problem_list app =
  List.map (fun p ->
      cat [ p.severity; v "\t";
            (match p.file with
             | Some f -> cat [ f; (match p.line with Some l -> cat [ v ":"; int l ] | None -> Jstr.empty) ]
             | None -> v "-");
            v "\t"; p.message ])
    (app.problems ())
let problems_or_none app = match problem_list app with [] -> v "No problems." | l -> Jstr.concat ~sep:(v "\n") l

let no_text path = fail [ v "No text file "; str path; v " in the project (see list_files)." ]
let get input k = if Jv.is_none input then Jv.undefined else Jv.get input k
let number x = Jv.to_float (Jv.apply (Jv.get Jv.global "Number") [| x |])
let plural n = if n > 1 then v "s" else Jstr.empty

let binary_re = Js.re {|\.[^.]*$|}

let tools app = [
  { name = "list_files";
    description = "The files of the project: path, size in bytes, and whether it is text. The main file is marked.";
    input_schema = {|{"type":"object","properties":{}}|};
    run = (fun _ ->
        let main = app.main () in
        let lines = List.map (fun f ->
            cat [ f.path; v "\t"; int f.size; v "\t"; v (if f.text then "text" else "binary");
                  (match main with Some m when Jstr.equal m f.path -> v "\tmain" | _ -> Jstr.empty) ])
            (app.files ()) in
        text (match lines with [] -> v "No files." | l -> Jstr.concat ~sep:(v "\n") l)) };
  { name = "read_file";
    description = Printf.sprintf "A text file of the project as currently edited (not yet saved edits included), its lines \
                                  numbered from 1. At most %d lines at a time: ask for a range of a long file." max_lines;
    input_schema = {|{"type":"object","properties":{"path":{"type":"string","description":"As listed by list_files"},"from_line":{"type":"integer","description":"First line (default 1)"},"to_line":{"type":"integer","description":"Last line, included (default: the end, within the limit)"}},"required":["path"]}|};
    run = (fun input ->
        let path = get input "path" in
        match app.text path with
        | None -> no_text path
        | Some t ->
          let from_line = get input "from_line" in
          let from_line = if Jv.is_undefined from_line then Jv.of_int 1 else from_line in
          text (lines_in (str path) t ~from_line ~to_line:(get input "to_line") ())) };
  { name = "get_problems";
    description = "The errors and warnings of the last run of TeX (as in the Problems pane), with their file and \
                   line, and whether TeX is still compiling.";
    input_schema = {|{"type":"object","properties":{}}|};
    run = (fun _ -> text (cat [ v "Status: "; app.status (); v "\n"; problems_or_none app ])) };
  { name = "edit_file";
    description = "Changes a text file of the project: each old_text, found exactly once in the file as it is \
                   now, is replaced by its new_text. Made at once, in the editor, where the user sees it and keeps \
                   or undoes it; the document compiles with it. Then call wait_compiled to see whether it works. \
                   Keep the changes to what was asked; read the file first.";
    input_schema = {|{"type":"object","properties":{"path":{"type":"string","description":"As listed by list_files"},"edits":{"type":"array","description":"Replacements, in any order, not overlapping","items":{"type":"object","properties":{"old_text":{"type":"string","description":"The exact text to replace, with enough of the text around it to be found once"},"new_text":{"type":"string","description":"Its replacement"}},"required":["old_text","new_text"]}}},"required":["path","edits"]}|};
    run = (fun input ->
        let path = get input "path" and edits = get input "edits" in
        if app.text path = None then no_text path;
        let* ranges = app.edit path (fun t -> changes_of path t edits) in
        if ranges = [] then text (v "Nothing to change: the new texts are the old ones.")
        else begin
          let lines = Array.of_list (lines_of (Option.value (app.text path) ~default:Jstr.empty)) in
          let n = Array.length lines in
          let shown = List.map (fun (from, to_) ->
              let a = max 1 (from - 2) and b = min n (to_ + 2) in
              numbered (Array.to_list (Array.sub lines (a - 1) (max 0 (b - a + 1)))) a) ranges in
          let k = List.length ranges in
          text (cat [ v "Changed "; str path; v " ("; int k; v " place"; plural k; v "), for the user to keep or undo. Now:\n";
                      Jstr.concat ~sep:(v "\n   …\n") shown ])
        end) };
  { name = "create_file";
    description = "Creates a text file of the project (a chapter, a bibliography, a style), shown in the editor, \
                   where the user keeps or deletes it. Not for a file that exists: change it with edit_file. To be \
                   typeset, a new file must be read by the document: \\input or \\include it from another file.";
    input_schema = {|{"type":"object","properties":{"path":{"type":"string","description":"Relative to the project, folders included (chapters/intro.tex)"},"content":{"type":"string"}},"required":["path","content"]}|};
    run = (fun input ->
        let content = get input "content" in
        if Jv.typeof content <> v "string" then fail [ v "content is a string." ];
        let content = Jv.to_jstr content in
        let* made = app.create (get input "path") content in
        let n = List.length (lines_of content) in
        text (cat [ v "Created "; made; v " ("; int n; v " line"; plural n; v "), for the user to keep or delete." ])) };
  { name = "wait_compiled";
    description = "Waits until TeX has compiled the document as it is now (after edit_file), then gives the \
                   errors and warnings, as get_problems.";
    input_schema = {|{"type":"object","properties":{}}|};
    run = (fun _ ->
        (* (Promise.race: the first) *)
        let done_, set = Fut.create () in
        let settled = ref false in
        let set d = if not !settled then (settled := true; set d) in
        Fut.await (app.compiled ()) (fun _ -> set true);
        ignore (Brr.G.set_timeout ~ms:60000 (fun () -> set false));
        Fut.bind done_ (fun d ->
            text (cat [ v "Status: "; (if d then app.status () else v "still compiling after a minute"); v "\n";
                        problems_or_none app ]))) };
  { name = "get_log";
    description = "The TeX log of the last run: its last lines, or the lines matching a regular expression with \
                   some lines after each.";
    input_schema = {|{"type":"object","properties":{"last":{"type":"integer","description":"The number of last lines (default 150)"},"pattern":{"type":"string","description":"A JavaScript regular expression, instead of the last lines"},"after":{"type":"integer","description":"With pattern: lines shown after each match (default 4)"}}}|};
    run = (fun input ->
        let log = app.log () in
        let pattern = get input "pattern" in
        if Js.truthy pattern then begin
          let after = get input "after" in
          text (lines_in (v "The log") log ~pattern ~after:(if Jv.is_undefined after then 4. else number after) ())
        end else begin
          let lines = lines_of log in
          let total = List.length lines in
          let last = get input "last" in
          let n = min (max 1 (if Jv.is_undefined last then 150 else Js.to_int32 last)) max_lines in
          let k = min n total in
          text (numbered (List.filteri (fun i _ -> i >= total - k) lines) (max 1 (total - n + 1)))
        end) };
  { name = "render_page";
    description = Printf.sprintf "An image of a page of the output as the user sees it, %d px wide: to check the \
                                  layout (overfull lines, figures, a slide that overflows). With region, a part of it drawn larger, \
                                  up to %d times. Coordinates, also those of source_at and place_of: px of the whole page's image, \
                                  from its top left corner." page_px zoom;
    input_schema = {|{"type":"object","properties":{"page":{"type":"integer","description":"From 1"},"region":{"type":"array","items":{"type":"number"},"description":"[x0, y0, x1, y1], to zoom in"}},"required":["page"]}|};
    run = (fun input ->
        let page = get input "page" and region = get input "region" in
        let index = page_index app page in
        let* (width, height) = app.pages.size index in
        let px = float page_px in
        let scale = px /. width in
        let full_height = Js.round (height *. scale) in
        let page_n = int (index + 1) in
        let* bp, shown =
          guard (fun () ->
              if not (Js.truthy region) then
                Fut.return (Ok (None, cat [ v "page "; page_n; v " of "; int (app.pages.count ()); v ", "; int page_px; v "×";
                                            num full_height; v " px" ]))
              else begin
                if not (Jv.is_array region) || Jv.Jarray.length region <> 4 then fail [ v "region is [x0, y0, x1, y1]." ];
                let r = Array.init 4 (fun i -> number (Jv.Jarray.get region i)) in
                let x0 = Float.max 0. r.(0) and y0 = Float.max 0. r.(1) in
                let x1 = Float.min px r.(2) and y1 = Float.min full_height r.(3) in
                if not (x1 > x0 && y1 > y0) then
                  fail [ v "An empty region: the page is "; int page_px; v "×"; num full_height; v " px." ];
                (* (no smaller than 1/zoom of the page's width) *)
                let w = Float.max (x1 -. x0) (px /. float zoom) in
                let h = Float.max (y1 -. y0) (px /. float zoom *. (y1 -. y0) /. (x1 -. x0)) in
                let x0 = Float.max 0. (Float.min x0 (px -. w)) and y0 = Float.max 0. (Float.min y0 (full_height -. h)) in
                let box = [| x0; y0; x0 +. w; y0 +. h |] in
                Fut.return (Ok (Some (Array.map (fun c -> c /. scale) box),
                                cat [ v "page "; page_n; v ", its region [";
                                      Jstr.concat ~sep:(v ", ") (Array.to_list (Array.map (fun c -> num (Js.round c)) box));
                                      v "] (px of the page's "; int page_px; v "×"; num full_height;
                                      v " image), drawn "; num (Js.round (px /. w *. 10.) /. 10.); v " times larger" ]))
              end) in
        let* image = app.pages.image index page_px bp in
        Fut.return (Ok (Text_images (cat [ v "The image of "; shown; v "." ], [ image ])))) };
  { name = "source_at";
    description = Printf.sprintf "The place in the sources (file, line, column) of what is drawn at a point of a page (or the text nearest it), \
                                  in px of render_page's image of the whole page (%d px wide). Exact, from the engine; \
                                  text made by a macro is placed at the macro call." page_px;
    input_schema = {|{"type":"object","properties":{"page":{"type":"integer","description":"From 1"},"x":{"type":"number"},"y":{"type":"number"}},"required":["page","x","y"]}|};
    run = (fun input ->
        let page = get input "page" and x = get input "x" and y = get input "y" in
        let index = page_index app page in
        let* (width, _) = app.pages.size index in
        let scale = float page_px /. width in
        let* found = app.pages.source_at index (number x /. scale) (number y /. scale) in
        match found with
        | `No_tags -> Fut.return (Error (Jv.Error.v (v "The engine of this project does not tell the places (no tags).")))
        | `Nothing -> text (cat [ v "Nothing of the sources at ("; str x; v ", "; str y; v ") of page "; str page; v "." ])
        | `Found f ->
          let line = if f.line < 1 then None
            else Option.bind (app.text (Jv.of_jstr f.source_path)) (fun t -> List.nth_opt (lines_of t) (f.line - 1)) in
          text (cat [ f.source_path; v ":"; int f.line; v ", column "; int (f.column + 1);
                      (match line with Some l -> cat [ v ":\n"; numbered [ l ] f.line ] | None -> Jstr.empty) ])) };
  { name = "place_of";
    description = Printf.sprintf "Where a line of the sources is in the output: the pages, and the boxes of its text on \
                                  them, in px of render_page's images of the whole pages (%d px wide)." page_px;
    input_schema = {|{"type":"object","properties":{"path":{"type":"string"},"line":{"type":"integer","description":"From 1"}},"required":["path","line"]}|};
    run = (fun input ->
        let path = get input "path" and line = get input "line" in
        if app.text path = None then no_text path;
        let* places = app.pages.places_of path line in
        match places with
        | None -> Fut.return (Error (Jv.Error.v (v "The engine of this project does not tell the places (no tags).")))
        | Some [] -> text (cat [ str path; v ":"; str line; v " is on no page (not typeset, or not yet)." ])
        | Some places ->
          let rec go acc = function
            | [] -> text (cat [ str path; v ":"; str line; v " is on "; Jstr.concat ~sep:(v "; ") (List.rev acc) ])
            | (page, rects) :: rest ->
              let* (width, _) = app.pages.size page in
              let scale = float page_px /. width in
              let boxes = List.filteri (fun i _ -> i < 8) rects |> List.map (fun r ->
                  cat [ v "["; Jstr.concat ~sep:(v ", ") (List.map (fun c -> num (Js.round (c *. scale))) [ r.x0; r.y0; r.x1; r.y1 ]); v "]" ]) in
              go (cat [ v "page "; int (page + 1);
                        (if boxes <> [] then cat [ v ": "; Jstr.concat ~sep:(v " ") boxes; (if List.length rects > 8 then v " …" else Jstr.empty) ]
                         else v " (by a macro: no box of its own)") ] :: acc) rest in
          go [] places) };
  { name = "bundle_file";
    description = "A file of the TeX Live of the project (a package, a class, a font definition...), by its \
                   name as TeX finds it (beamer.cls, amsmath.sty): a range of lines, or the lines matching a \
                   regular expression (e.g. a \\def of a macro). Read only. A name not found lists those like it.";
    input_schema = {|{"type":"object","properties":{"name":{"type":"string"},"from_line":{"type":"integer"},"to_line":{"type":"integer"},"pattern":{"type":"string","description":"A JavaScript regular expression, instead of a range"}},"required":["name"]}|};
    run = (fun input ->
        let name = get input "name" in
        let* t = app.bundle_text name in
        match t with
        | Some t ->
          let from_line = get input "from_line" in
          let from_line = if Jv.is_undefined from_line then Jv.of_int 1 else from_line in
          guard (fun () -> text (lines_in (str name) t ~from_line ~to_line:(get input "to_line") ~pattern:(get input "pattern") ()))
        | None ->
          let* names = app.bundle_names () in
          let stem = Jstr.lowercased (Js.replace binary_re ~by:"" (str name)) in
          let like = List.filteri (fun i _ -> i < 30) (List.filter (fun n -> includes (Jstr.lowercased n) stem) names) in
          Fut.return (Error (Jv.Error.v (cat [ v "No "; str name; v " in this TeX Live.";
                                               (if like <> [] then cat [ v " Names like it: "; Jstr.concat ~sep:(v ", ") like ] else Jstr.empty) ])))) };
  { name = "where";
    description = "Where the user is now: the file open in the editor, the cursor and the selection, the pages \
                   of the document where the cursor's line is, the pages on screen in the preview, and for slides \
                   the frame of the cursor and the slide shown. Each message of the user comes with it; call it \
                   again when the user may have moved, or after the document changed.";
    input_schema = {|{"type":"object","properties":{}}|};
    run = (fun _ -> text (where_text (app.where ()))) };
]

(* ---------------------------------------------------------------
   The bridge: assistTools(app) of assist-tools.js, its app of index.html *)

let await_js p = Js.await_js (Jv.Promise.resolve p)
let call o k args = Jv.call o k args

let where_of_js w =
  let truthy_int x = if Js.truthy x then Some (Jv.to_int x) else None in
  let place p = { line = Jv.to_int (Jv.get p "line"); column = Jv.to_int (Jv.get p "column") } in
  let preview = Jv.get w "preview" in
  {
    file = (let f = Jv.get w "file" in if Js.truthy f then Some (str f) else None);
    cursor = (let c = Jv.get w "cursor" in if Jv.is_none c then { line = 0; column = 0 } else place c);
    selection = (let s = Jv.get w "selection" in
                 if Js.truthy s then Some (place (Jv.get s "from"), place (Jv.get s "to"), str (Jv.get s "text")) else None);
    cursor_pages = (let p = Jv.get w "cursorPages" in if Js.truthy p then Some (Jv.to_list Jv.to_int p) else None);
    preview = (Jv.to_int (Jv.get preview "page"),
               (let o = Jv.get preview "onScreen" in if Jv.is_none o then [] else Jv.to_list Jv.to_int o),
               (let c = Jv.get preview "count" in if Js.truthy c then Jv.to_int c else 0));
    slides = (let s = Jv.get w "slides" in
              if not (Js.truthy s) then None
              else Some {
                  frame = (let f = Jv.get s "frame" in
                           if not (Js.truthy f) then None
                           else Some { number = Jv.to_int (Jv.get f "number");
                                       title = (let t = Jv.get f "title" in if Js.truthy t then Some (str t) else None);
                                       from = Jv.to_int (Jv.get f "from"); to_ = Jv.to_int (Jv.get f "to") });
                  slide = truthy_int (Jv.get s "slide");
                  slide_window = truthy_int (Jv.get s "slideWindow") });
  }

let app_of_js a =
  let pages = Jv.get a "pages" and bundle = Jv.get a "bundle" in
  let promise k args ok = Fut.map (Result.map ok) (guard (fun () -> await_js (Jv.call a k args))) in
  {
    files = (fun () -> Jv.to_list (fun f ->
        { path = str (Jv.get f "path"); size = Jv.to_int (Jv.get f "size"); text = Js.truthy (Jv.get f "text") })
        (call a "files" [||]));
    main = (fun () -> let m = call a "main" [||] in if Jv.is_none m then None else Some (str m));
    text = (fun path -> let t = call a "text" [| path |] in if Jv.is_none t then None else Some (Jv.to_jstr t));
    problems = (fun () -> Jv.to_list (fun p ->
        { severity = str (Jv.get p "severity");
          file = (let f = Jv.get p "file" in if Js.truthy f then Some (str f) else None);
          line = (let l = Jv.get p "line" in if Js.truthy l then Some (Jv.to_int l) else None);
          message = str (Jv.get p "message") })
        (call a "problems" [||]));
    log = (fun () -> Jv.to_jstr (call a "log" [||]));
    status = (fun () -> str (call a "status" [||]));
    edit = (fun path changes_of ->
        let f = Jv.callback ~arity:1 (fun t ->
            Jv.of_list (fun (c : change) -> Jv.obj [| "from", Jv.of_int c.from; "to", Jv.of_int c.to_; "insert", Jv.of_jstr c.insert |])
              (changes_of (Jv.to_jstr t))) in
        promise "edit" [| path; f |]
          (Jv.to_list (fun r -> Jv.to_int (Jv.get r "from"), Jv.to_int (Jv.get r "to"))));
    create = (fun path content -> promise "create" [| path; Jv.of_jstr content |] str);
    compiled = (fun () -> promise "compiled" [||] ignore);
    where = (fun () -> where_of_js (call a "where" [||]));
    pages = {
      count = (fun () -> Jv.to_int (call pages "count" [||]));
      size = (fun i -> Fut.map (Result.map (fun s -> Jv.to_float (Jv.get s "width"), Jv.to_float (Jv.get s "height")))
                 (guard (fun () -> await_js (Jv.call pages "size" [| Jv.of_int i |]))));
      image = (fun i w region ->
          Fut.map (Result.map (fun r -> { media_type = str (Jv.get r "media_type"); data = str (Jv.get r "data") }))
            (guard (fun () -> await_js (Jv.call pages "image"
                                          [| Jv.of_int i; Jv.of_int w; Js.nullable (Jv.of_array Jv.of_float) region |]))));
      source_at = (fun i x y ->
          Fut.map (Result.map (fun f ->
              if Jv.is_undefined f then `No_tags
              else if not (Js.truthy f) then `Nothing
              else `Found { source_path = str (Jv.get f "path"); line = Jv.to_int (Jv.get f "line");
                            column = Jv.to_int (Jv.get f "column") }))
            (guard (fun () -> await_js (Jv.call pages "sourceAt" [| Jv.of_int i; Jv.of_float x; Jv.of_float y |]))));
      places_of = (fun path line ->
          Fut.map (Result.map (fun p ->
              if Jv.is_null p then None
              else Some (Jv.to_list (fun pl ->
                  Jv.to_int (Jv.get pl "page"),
                  Jv.to_list (fun r -> let f k = Jv.to_float (Jv.get r k) in { x0 = f "x0"; y0 = f "y0"; x1 = f "x1"; y1 = f "y1" })
                    (Jv.get pl "rects")) p)))
            (guard (fun () -> await_js (Jv.call pages "placesOf" [| path; line |]))));
    };
    bundle_text = (fun name -> Fut.map (Result.map (fun t -> if Jv.is_none t then None else Some (Jv.to_jstr t)))
                      (guard (fun () -> await_js (Jv.call bundle "text" [| name |]))));
    bundle_names = (fun () -> Fut.map (Result.map (Jv.to_list str)) (guard (fun () -> await_js (Jv.call bundle "names" [||]))));
  }

let output_js = function
  | Text t -> Jv.of_jstr t
  | Text_images (t, images) ->
    Jv.obj [| "text", Jv.of_jstr t;
              "images", Jv.of_list (fun i -> Jv.obj [| "media_type", Jv.of_jstr i.media_type; "data", Jv.of_jstr i.data |]) images |]

let tool_js t =
  Jv.obj [| "_ml", Jv.repr t; "name", Jv.of_string t.name; "description", Jv.of_string t.description;
            "input_schema", Jv.call (Jv.get Jv.global "JSON") "parse" [| Jv.of_string t.input_schema |];
            "run", Jv.callback ~arity:1 (fun input ->
                Fut.to_promise ~ok:output_js (guard (fun () -> t.run input))) |]

let exports =
  Jv.obj [|
    "assistTools", Jv.callback ~arity:1 (fun app -> Jv.of_list tool_js (tools (app_of_js app)));
    "whereText", Jv.callback ~arity:1 (fun w -> Jv.of_jstr (where_text (where_of_js w)));
  |]
