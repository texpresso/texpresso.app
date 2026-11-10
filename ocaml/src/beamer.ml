(* Beamer documents: the frames of a source, for the outline of the editor.

     Beamer.is_beamer text   (* the text loads the beamer class *)
     Beamer.frames text      (* [{ from; to_; title }]: lines of \begin{frame} and \end{frame} *)

   (A port of ui/beamer.js.) *)

type frame = { from : int; mutable to_ : int; mutable title : Jstr.t option }

let beamer_class = Js.re ~flags:"m" {|^[^%\n]*\\documentclass\s*(\[[^\]]*\])?\s*\{beamer\}|}
let is_beamer text = Js.test beamer_class text

let comment_re = Js.re {|(^|[^\\])%.*$|}
(* The text of a line before its comment *)
let code line = Js.replace comment_re ~by:"$1" line

(* text[i], "" out of it *)
let ch = Js.char_at
let is c s = Jstr.equal c (Jstr.v s)

(* The contents of the group starting at text[i] = open, and its end *)
let group text i open_ close =
  if not (is (ch text i) open_) then None
  else begin
    let n = Jstr.length text in
    let depth = ref 0 and j = ref i and found = ref None in
    while !found = None && !j < n do
      let c = ch text !j in
      if is c "\\" then incr j
      else if is c open_ then incr depth
      else if is c close then begin
        decr depth;
        if !depth = 0 then found := Some (Jstr.slice ~start:(i + 1) ~stop:!j text, !j + 1)
      end;
      incr j
    done;
    !found
  end

(* The title given after \begin{frame}: <overlays>[options]{title} *)
let title_after_begin rest =
  let i = ref 0 and stop = ref false in
  while not !stop do
    while is (ch rest !i) " " || is (ch rest !i) "\t" do incr i done;
    match (match group rest !i "<" ">" with None -> group rest !i "[" "]" | g -> g) with
    | Some (_, end_) -> i := end_
    | None -> stop := true
  done;
  Option.map fst (group rest !i "{" "}")

let clean title =
  title
  |> Js.replace (Js.re ~flags:"g" {|\\[a-zA-Z@]+\*?\s*|}) ~by:" "
  |> Js.replace (Js.re ~flags:"g" "[{}~]") ~by:" "
  |> Js.replace (Js.re ~flags:"g" {|\s+|}) ~by:" "
  |> Jstr.trim

let begin_frame_re = Js.re {|\\begin\s*\{frame\}|}
let frametitle_re = Js.re {|\\frametitle\s*(?:<[^>]*>)?\s*(?:\[[^\]]*\])?\s*\{|}
let end_frame_re = Js.re {|\\end\s*\{frame\}|}
let frames text =
  let lines = Array.of_list (Jstr.cuts ~sep:Jstr.nl text) in
  let result = ref [] and current = ref None in
  Array.iteri (fun n line ->
      let line = code line in
      let begin_ = Js.exec begin_frame_re line in
      (match begin_, !current with
       | Some b, None ->
         let title = title_after_begin (Jstr.slice ~start:(Brr.Regexp.Result.stop_index b) line) in
         let f = { from = n + 1; to_ = 0; title = Option.map clean title } in
         current := Some f;
         result := f :: !result
       | _ -> ());
      (match !current with
       | Some ({ title = None; _ } as f) ->
         (match Js.exec frametitle_re line with
          | Some m ->
            let g = group line (Brr.Regexp.Result.stop_index m - 1) "{" "}" in
            f.title <- Some (clean (match g with Some (t, _) -> t | None -> Jstr.empty))
          | None -> ())
       | _ -> ());
      match !current with
      | Some f when Js.test end_frame_re line
                 && not (match begin_ with
                     | Some b -> n + 1 = f.from
                                 && Jstr.find_sub ~sub:(Jstr.v "\\end") line
                                    |> Option.value ~default:(-1) < Brr.Regexp.Result.start_index b
                     | None -> false) ->
        f.to_ <- n + 1;
        current := None
      | _ -> ())
    lines;
  (match !current with Some f -> f.to_ <- Array.length lines | None -> ());
  List.rev !result

let exports =
  Jv.obj [|
    "isBeamer", Jv.callback ~arity:1 (fun text -> Jv.of_bool (is_beamer (Jv.to_jstr text)));
    "frames", Jv.callback ~arity:1 (fun text ->
        Jv.of_list (fun f -> Jv.obj [| "from", Jv.of_int f.from; "to", Jv.of_int f.to_;
                                       "title", Js.nullable Jv.of_jstr f.title |])
          (frames (Jv.to_jstr text)));
  |]
