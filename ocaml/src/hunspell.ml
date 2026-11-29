(* Flags are numbered as they are met. A line of the .aff missing a field
   (an affix without its text) takes it empty.

   (A port of ui/hunspell.js.) *)

let max_suggestions = 8

module Tbl = Js.Tbl

let v = Jstr.v
let len = Js.Str.length
let ch = Js.Str.char_at (* s[i], "" out of it *)
let slice ?(start = 0) ?stop s = match stop with Some e -> Js.Str.slice s start e | None -> Js.Str.slice_from s start
let lower = Js.Str.lower
let upper = Js.Str.upper
let ( ^^ ) = Js.Str.append
let index_of ?(from = 0) s sub = Js.Str.index_of s sub from

(* (constants: converted once) *)
let s_space = v " "
let s_slash = v "/"
let s_dot = v "."
let s_tab = v "\t"
let s_zero = v "0"
let s_yes = v "Y"
let s_nul = v "\000"
let s_bar = v "|"
let s_caret = v "^"
let s_close = v "]"
let s_open_ = v "["
let s_dash = v "-"
let s_comma = v ","
let s_quote = v "'"
let s_hash = v "#"
let s_undefined_ = v "undefined"
let s_open_paren = v "("
let s_close_paren = v ")"

(* [...s]: the code points *)
let code_points s = Array.to_list (Js.chars s)

(* A flag set: the numbers of its flags, sorted. Flag -1: undefined (no
   set has it) *)
type flags = int array

let has (s : flags) f =
  let rec go lo hi = lo < hi && (let mid = (lo + hi) / 2 in
                                 if s.(mid) = f then true else if s.(mid) < f then go (mid + 1) hi else go lo mid) in
  f >= 0 && go 0 (Array.length s)

let undefined = -1

type rule = {
  flag : int;
  cross : bool;
  strip : Jstr.t;
  add : Jstr.t;
  cont : flags;
  cond : Jstr.t -> bool;
}

(* The roots and the affixes by their text without accents, in lower case *)
type unaccented = { u_roots : Jstr.t list Tbl.t; u_prefixes : rule list Tbl.t; u_suffixes : rule list Tbl.t }

type t = {
  mutable flag_type : string;
  mutable aliases : Jstr.t list array option; (* AF: the flag sets by number *)
  prefixes : rule list Tbl.t;               (* affix text → rules, in order *)
  suffixes : rule list Tbl.t;
  mutable max_prefix : int;
  mutable max_suffix : int;
  mutable rep : (Jstr.t * Jstr.t) list;
  mutable map : Jstr.t array list;          (* MAP: related characters (or strings, in parentheses) *)
  mutable unaccented : unaccented option;  (* made when needed *)
  mutable iconv : (Jstr.t * Jstr.t) list;
  mutable key : Jstr.t;
  mutable try_ : Jstr.t;
  mutable ignore : Jstr.t list option;      (* code points *)
  mutable compound_min : int;
  mutable full_strip : bool;
  numbers : int Tbl.t;                      (* flag → its number *)
  mutable names : Jstr.t array;             (* number → its flag (made when needed) *)
  words : flags list Tbl.t;                 (* word → its flag sets (homonyms) *)
  cache : flags list option Tbl.t;          (* find's results, while the words looked up repeat *)
  (* the flags of the .aff *)
  mutable need_affix : int;
  mutable forbidden : int;
  mutable keep_case : int;
  mutable only_in_compound : int;
  mutable no_suggest : int;
  mutable any : int;
  mutable begin_ : int;
  mutable middle : int;
  mutable end_ : int;
  mutable compounds : bool;
  (* n-gram suggestions: MAXNGRAMSUGS, MAXDIFF, ONLYMAXDIFF; the affix
     rules by flag (made when needed) *)
  mutable max_ngram : int;
  mutable max_diff : int;
  mutable only_max_diff : bool;
  mutable by_flag : ((int, rule list) Hashtbl.t * (int, rule list) Hashtbl.t) option;
  mutable roots : (Jstr.t * Jstr.t * flags) array option; (* those suggested: lowered, as written, flags *)
}

let number t flag =
  match Tbl.find_opt t.numbers flag with
  | Some n -> n
  | None -> let n = Tbl.length t.numbers in Tbl.replace t.numbers flag n; n

let set_of t flags : flags =
  let a = Array.of_list (List.sort_uniq compare (List.map (number t) flags)) in a

let digits_re = Js.re {|^\d+$|}
let pairs_re = Js.re ~flags:"gs" ".."

(* The flags of a string, as the dictionary writes them *)
let parse_flags t (s : Jstr.t option) : Jstr.t list =
  match s with
  | None -> []
  | Some s when Jstr.is_empty s -> []
  | Some s ->
    match t.aliases with
    | Some aliases when Js.test digits_re s ->
      let k = int_of_float (Js.number s) - 1 in
      (* (the aliases are numbers of the flags: back to strings) *)
      if k >= 0 && k < Array.length aliases then aliases.(k) else []
    | _ ->
      match t.flag_type with
      | "long" -> Array.to_list (Array.map Brr.Regexp.Result.match' (Js.match_all pairs_re s))
      | "num" -> List.filter (fun f -> not (Jstr.is_empty f)) (Jstr.cuts ~sep:s_comma s)
      | _ -> code_points s

let strip_ignored t s =
  match t.ignore with
  | None -> s
  | Some ignore -> Jstr.concat (List.filter (fun c -> not (List.exists (Js.Str.equal c) ignore)) (code_points s))

(* The condition of an affix rule ([abc], [^abc], ., letters) as a test of
   the root: at its start for a prefix, at its end for a suffix *)
type part = Any of Jstr.t list | Not of Jstr.t list | Dot

let condition cond prefix =
  if Js.Str.equal cond s_dot then fun _ -> true
  else begin
    let parts = Dynarray.create () in
    let n = len cond and i = ref 0 and stop = ref false in
    while not !stop && !i < n do
      let c = ch cond !i in
      if Js.Str.equal c s_open_ then begin
        let j = index_of ~from:!i cond s_close in
        if j < 0 then stop := true
        else begin
          let body = slice ~start:(!i + 1) ~stop:j cond in
          Dynarray.add_last parts (if Js.Str.equal (ch body 0) s_caret then Not (code_points (slice ~start:1 body))
                                   else Any (code_points body));
          i := j + 1
        end
      end else begin
        Dynarray.add_last parts (if Js.Str.equal c s_dot then Dot else Any [ c ]);
        incr i
      end
    done;
    let parts = Dynarray.to_array parts in
    let n = Array.length parts in
    let test p c = match p with
      | Dot -> true
      | Any l -> List.exists (Js.Str.equal c) l
      | Not l -> not (List.exists (Js.Str.equal c) l) in
    if prefix then fun root ->
      len root >= n && (let rec go k = k = n || (test parts.(k) (ch root k) && go (k + 1)) in go 0)
    else fun root ->
      let o = len root - n in
      o >= 0 && (let rec go k = k = n || (test parts.(k) (ch root (o + k)) && go (k + 1)) in go 0)
  end

let newline_re = Js.re {|\r?\n|}
let spaces_re = Js.re {|\s+|}
let bom_re = Js.re "^\xef\xbb\xbf"
let underscores_re = Js.re ~flags:"g" "_"

let fields line = Array.to_list (Js.split spaces_re (Jstr.trim line))
let nth l k = List.nth_opt l k

let parse_aff t text =
  let lines = Js.split newline_re text in
  let n_lines = Array.length lines in
  let special = Js.Strings.create 16 in
  let i = ref 0 in
  while !i < n_lines do
    let line = Js.replace bom_re ~by:"" lines.(!i) in
    if not (Jstr.is_empty line) && not (Js.Str.equal (ch line 0) s_hash) then begin
      let f = fields line in
      let arg k = nth f k in
      match Jstr.to_string (List.hd f) with
      | "FLAG" -> t.flag_type <- (match arg 1 with Some s -> Jstr.to_string s | None -> "char")
      | "AF" ->
        let n = Js.number (Option.value (arg 1) ~default:s_undefined_) in
        let aliases = Dynarray.create () in
        t.aliases <- Some [||];
        let k = ref 0 in
        while float !k < n && !i + 1 < n_lines do
          incr i;
          let flags = parse_flags t (nth (fields lines.(!i)) 1) in
          Dynarray.add_last aliases flags;
          t.aliases <- Some (Dynarray.to_array aliases);
          incr k
        done
      | ("PFX" | "SFX") as cmd ->
        let name = arg 1 and cross = arg 2 and count = Js.number (Option.value (arg 3) ~default:s_undefined_) in
        let prefix = cmd = "PFX" in
        let k = ref 0 and stop = ref false in
        while not !stop && float !k < count && !i + 1 < n_lines do
          incr i;
          let g = fields lines.(!i) in
          if not (Js.Str.equal (List.hd g) (v cmd)) then (decr i; stop := true)
          else begin
            let strip = Option.value (nth g 2) ~default:Jstr.empty in
            let strip = if Js.Str.equal strip s_zero then Jstr.empty else strip in
            let add = Option.value (nth g 3) ~default:Jstr.empty in
            let cond = Option.value (nth g 4) ~default:s_dot in
            let add, cont = match index_of add s_slash with
              | slash when slash >= 0 -> slice ~stop:slash add, parse_flags t (Some (slice ~start:(slash + 1) add))
              | _ -> add, [] in
            let add = if Js.Str.equal add s_zero then Jstr.empty else add in
            let add = strip_ignored t add in
            let rule = { flag = (match name with Some n -> number t n | None -> undefined);
                         cross = (match cross with Some c -> Js.Str.equal c s_yes | None -> false);
                         strip; add; cont = set_of t cont; cond = condition cond prefix } in
            let table = if prefix then t.prefixes else t.suffixes in
            Tbl.replace table add ((match Tbl.find_opt table add with Some l -> l | None -> []) @ [ rule ]);
            if prefix then t.max_prefix <- Int.max t.max_prefix (len add) else t.max_suffix <- Int.max t.max_suffix (len add);
            incr k
          end
        done
      | ("REP" | "ICONV") as cmd ->
        let n = Js.number (Option.value (arg 1) ~default:s_undefined_) in
        (* (the first line has the count; a table may be repeated) *)
        if Float.is_integer n && List.length f <= 2 then begin
          let k = ref 0 and stop = ref false and list = ref [] in
          while not !stop && float !k < n && !i + 1 < n_lines do
            incr i;
            let g = fields lines.(!i) in
            if not (Js.Str.equal (List.hd g) (v cmd)) then (decr i; stop := true)
            else begin
              let under s = Js.replace underscores_re ~by:" " s in
              list := (under (Option.value (nth g 1) ~default:Jstr.empty),
                       under (Option.value (nth g 2) ~default:Jstr.empty)) :: !list;
              incr k
            end
          done;
          if cmd = "REP" then t.rep <- t.rep @ List.rev !list else t.iconv <- t.iconv @ List.rev !list
        end
      | "FULLSTRIP" -> t.full_strip <- true
      | "MAP" when List.length f > 2 || not (Float.is_integer (Js.number (Option.value (arg 1) ~default:s_undefined_))) ->
        (* (a group: its characters, or strings in parentheses) *)
        let group = ref [] and part = ref None in
        List.iter (fun c ->
            match !part with
            | Some p when Js.Str.equal c s_close_paren -> group := Jstr.concat (List.rev p) :: !group; part := None
            | Some p -> part := Some (c :: p)
            | None when Js.Str.equal c s_open_paren -> part := Some []
            | None -> group := c :: !group)
          (code_points (Option.value (arg 1) ~default:Jstr.empty));
        if List.length !group > 1 then t.map <- t.map @ [ Array.of_list (List.rev !group) ]
      | ("MAXNGRAMSUGS" | "MAXDIFF") as cmd ->
        let n = Js.number (Option.value (arg 1) ~default:s_undefined_) in
        if Float.is_integer n then (if cmd = "MAXDIFF" then t.max_diff <- int_of_float n else t.max_ngram <- int_of_float n)
      | "ONLYMAXDIFF" -> t.only_max_diff <- true
      | "KEY" -> Option.iter (fun k -> t.key <- k) (arg 1)
      | "TRY" -> t.try_ <- Option.value (arg 1) ~default:Jstr.empty
      | "IGNORE" -> t.ignore <- Some (code_points (Option.value (arg 1) ~default:Jstr.empty))
      | "COMPOUNDMIN" ->
        let n = Js.number (Option.value (arg 1) ~default:s_undefined_) in
        t.compound_min <- Int.max 1 (if Float.is_nan n || n = 0. then 3 else int_of_float n)
      | ("NEEDAFFIX" | "PSEUDOROOT" | "FORBIDDENWORD" | "KEEPCASE" | "ONLYINCOMPOUND" | "COMPOUNDFLAG"
        | "COMPOUNDBEGIN" | "COMPOUNDMIDDLE" | "COMPOUNDEND" | "COMPOUNDPERMITFLAG" | "NOSUGGEST" | "CIRCUMFIX") as cmd ->
        Js.Strings.replace special (if cmd = "PSEUDOROOT" then "NEEDAFFIX" else cmd)
          (match parse_flags t (arg 1) with f :: _ -> number t f | [] -> undefined)
      | _ -> ()
    end;
    incr i
  done;
  let flag name = Option.value (Js.Strings.find_opt special name) ~default:undefined in
  t.need_affix <- flag "NEEDAFFIX";
  t.forbidden <- flag "FORBIDDENWORD";
  t.keep_case <- flag "KEEPCASE";
  t.only_in_compound <- flag "ONLYINCOMPOUND";
  t.no_suggest <- flag "NOSUGGEST";
  t.any <- flag "COMPOUNDFLAG";
  t.begin_ <- flag "COMPOUNDBEGIN";
  t.middle <- flag "COMPOUNDMIDDLE";
  t.end_ <- flag "COMPOUNDEND";
  t.compounds <- List.exists (fun f -> f <> undefined) [ t.any; t.begin_; t.middle; t.end_ ]

let morphology_re = Js.re " [a-z][a-z]:"
let space_re = Js.re {|\s|}

let parse_dic t text =
  let lines = Js.split newline_re text in
  let sets = Tbl.create 1024 in
  for i = 1 to Array.length lines - 1 do
    let line = lines.(i) in
    if not (Jstr.is_empty line) && not (Js.Str.equal (ch line 0) s_tab) then begin
      (* word/flags, then morphology after a space or a tab ('\/' is a slash
         in the word) *)
      let line = List.hd (Jstr.cuts ~sep:s_tab line) in
      let n = len line in
      (* (the word: the slices between its escapes) *)
      let parts = ref [] and from = ref 0 and flags = ref Jstr.empty in
      let j = ref 0 and stop = ref false in
      while not !stop && !j < n do
        let c = Js.Str.code_at line !j in
        if c = 0x5c (* \\ *) && Js.Str.code_at line (!j + 1) = 0x2f then begin
          parts := s_slash :: slice ~start:!from ~stop:!j line :: !parts;
          incr j;
          from := !j + 1
        end
        else if c = 0x2f && !j > 0 then begin
          flags := Js.split space_re (slice ~start:(!j + 1) line) |> (fun a -> if Array.length a > 0 then a.(0) else Jstr.empty);
          stop := true
        end
        else if c = 0x20 && !j > 0 && Js.test morphology_re (slice ~start:!j ~stop:(!j + 4) line) then stop := true;
        if not !stop then incr j
      done;
      let last = slice ~start:!from ~stop:!j line in
      let word = Jstr.trim (match !parts with [] -> last | p -> Jstr.concat (List.rev (last :: p))) in
      if not (Jstr.is_empty word) then begin
        let word = strip_ignored t word in
        (* (the same flags for many words: one set) *)
        let set = match Tbl.find_opt sets !flags with
          | Some s -> s
          | None -> let s = set_of t (parse_flags t (Some !flags)) in Tbl.replace sets !flags s; s in
        Tbl.replace t.words word (match Tbl.find_opt t.words word with Some old -> old @ [ set ] | None -> [ set ])
      end
    end
  done

let create aff dic =
  let t = {
    flag_type = "char"; aliases = None; prefixes = Tbl.create 64; suffixes = Tbl.create 256; max_prefix = 0; max_suffix = 0;
    rep = []; map = []; unaccented = None; iconv = []; key = v "qwertyuiop|asdfghjkl|zxcvbnm"; try_ = Jstr.empty; ignore = None; compound_min = 3;
    full_strip = false; numbers = Tbl.create 256; names = [||]; words = Tbl.create 65536;
    cache = Tbl.create 1024; need_affix = undefined; forbidden = undefined; keep_case = undefined;
    only_in_compound = undefined; no_suggest = undefined; any = undefined; begin_ = undefined; middle = undefined;
    end_ = undefined; compounds = false; max_ngram = 4; max_diff = -1; only_max_diff = false; by_flag = None; roots = None;
  } in
  parse_aff t aff;
  parse_dic t dic;
  t

(* The flag sets of a word of the dictionary *)
let entries t word = match Tbl.find_opt t.words word with Some l -> l | None -> []

(* ---------------------------------------------------------------
   Checking *)

let convert t word =
  let word = List.fold_left (fun w (from, to_) ->
      if Js.Str.index_of w from 0 < 0 then w else Jstr.concat ~sep:to_ (Jstr.cuts ~sep:from w)) word t.iconv in
  strip_ignored t word

let forbidden_word t word = t.forbidden <> undefined && List.exists (fun s -> has s t.forbidden) (entries t word)

(* (root, rule) for the suffixes the word may end with *)
let suffix_roots t word f =
  let n = len word in
  for k = 0 to Int.min t.max_suffix (n - (if t.full_strip then 0 else 1)) do
    match Tbl.find_opt t.suffixes (slice ~start:(n - k) word) with
    | None -> ()
    | Some rules ->
      List.iter (fun rule ->
          let root = slice ~stop:(n - k) word ^^ rule.strip in
          if not (Jstr.is_empty root) && rule.cond root then f root rule)
        rules
  done

let prefix_roots t word f =
  let n = len word in
  for k = 0 to Int.min t.max_prefix (n - (if t.full_strip then 0 else 1)) do
    match Tbl.find_opt t.prefixes (slice ~stop:k word) with
    | None -> ()
    | Some rules ->
      List.iter (fun rule ->
          let root = rule.strip ^^ slice ~start:k word in
          if not (Jstr.is_empty root) && rule.cond root then f root rule)
        rules
  done

(* The flag sets that make the word (a root, or a root with affixes), or
   None. mode: None for a word alone, or the compound flags its part needs. *)
let find_new t word (mode : int list option) =
  let results = ref [] in
  let push s = results := s :: !results in
  (* (the flags of the affixes count too: a suffix of compounds) *)
  let has_ s f rules = has s f || List.exists (fun r -> has r.cont f) rules in
  let usable s rules =
    not (has s t.forbidden)
    && (not (List.is_empty rules) || not (has s t.need_affix))
    && (Option.is_some mode || not (has_ s t.only_in_compound rules))
    && (match mode with None -> true | Some m -> List.exists (fun f -> has_ s f rules) m) in
  (* The word as it is *)
  List.iter (fun s -> if usable s [] then push s) (entries t word);
  (* Suffixes (one, two, or a prefix too) *)
  suffix_roots t word (fun s rule ->
      List.iter (fun set -> if has set rule.flag && usable set [ rule ] && not (has rule.cont t.need_affix) then push set)
        (entries t s);
      (* Two suffixes: the inner one's continuation has this one's flag *)
      suffix_roots t s (fun root inner ->
          if has inner.cont rule.flag then
            List.iter (fun set -> if has set inner.flag && usable set [ rule; inner ] then push set) (entries t root));
      (* A prefix and this suffix *)
      if rule.cross then
        prefix_roots t s (fun root pre ->
            if pre.cross then
              List.iter (fun set ->
                  if (has set pre.flag || has rule.cont pre.flag) && has set rule.flag && usable set [ rule; pre ] then push set)
                (entries t root)));
  (* Prefixes *)
  prefix_roots t word (fun root rule ->
      List.iter (fun set -> if has set rule.flag && usable set [ rule ] && not (has rule.cont t.need_affix) then push set)
        (entries t root));
  match !results with [] -> None | r -> Some (List.rev r)

let flag_names t =
  if Array.length t.names <> Tbl.length t.numbers then begin
    let a = Array.make (Tbl.length t.numbers) Jstr.empty in
    Tbl.iter (fun f n -> a.(n) <- f) t.numbers;
    t.names <- a
  end;
  t.names

(* A mode of find: its flags, and the end of their key in the cache *)
type mode = { flags : int list; suffix : Jstr.t }

let mode t flags =
  let names = flag_names t in
  { flags; suffix = Jstr.concat (List.map (fun f -> s_nul ^^ (if f >= 0 then names.(f) else s_undefined_)) flags) }

(* found, cached for key *)
let store t key found =
  if Tbl.length t.cache > 50000 then Tbl.reset t.cache;
  Tbl.replace t.cache key found;
  found

(* (find_new called from two places: called from one, js_of_ocaml inlines
   it, and its closures are made at each call, found in the cache or not) *)
let find t word =
  match Tbl.find_opt t.cache word with Some r -> r | None -> store t word (find_new t word None)

let find_mode t m word =
  let key = word ^^ m.suffix in
  match Tbl.find_opt t.cache key with Some r -> r | None -> store t key (find_new t word (Some m.flags))

(* The word made of words that compound (COMPOUNDFLAG, or BEGIN, MIDDLE and
   END), from its part number index *)
let rec compound_of t word index depth =
  if depth > 6 then false
  else begin
    let min_ = t.compound_min and n = len word in
    let defined = List.filter (fun f -> f <> undefined) in
    let modes = defined [ t.any; (if index = 0 then t.begin_ else t.middle) ]
    and last = defined [ t.any; t.end_ ] in
    let modes = mode t modes and last = mode t last in
    let rec go i =
      if i > n - min_ then false
      else begin
        let head = slice ~stop:i word and rest = slice ~start:i word in
        if List.is_empty modes.flags || Option.is_none (find_mode t modes head) then go (i + 1)
        else begin
          if not (List.is_empty last.flags) && Option.is_some (find_mode t last rest) then true
          else begin
            (* (the rest capitalized in the dictionary: German nouns) *)
            let cap = upper (ch rest 0) ^^ slice ~start:1 rest in
            if not (List.is_empty last.flags) && not (Js.Str.equal cap rest) && Option.is_some (find_mode t last cap) then true
            else if compound_of t rest (index + 1) (depth + 1) then true
            else if not (Js.Str.equal cap rest) && compound_of t cap (index + 1) (depth + 1) then true
            else go (i + 1)
          end
        end
      end in
    go min_
  end

(* recased: the word is another case of the one written (KEEPCASE words
   are not) *)
let lookup ?(recased = false) t word =
  let ok sets = List.exists (fun s -> not (recased && has s t.keep_case)) sets in
  if forbidden_word t word then false
  else match find t word with
    | Some found when ok found -> true
    | _ -> t.compounds && compound_of t word 0 0

let check t word =
  let word = convert t word in
  if Jstr.is_empty word then true
  else if lookup t word then true
  else begin
    let lw = lower word in
    let cap = upper (ch word 0) ^^ lower (slice ~start:1 word) in
    (* Capitalized (the start of a sentence), or in capitals *)
    if Js.Str.equal word cap && not (Js.Str.equal lw word) then lookup ~recased:true t lw
    else if Js.Str.equal word (upper word) && not (Js.Str.equal lw word) then
      lookup ~recased:true t lw || lookup ~recased:true t cap
    else false
  end

(* A word to suggest *)
let good t word =
  check t word && (t.no_suggest = undefined || not (List.exists (fun s -> has s t.no_suggest) (entries t word)))

(* ---------------------------------------------------------------
   Suggestions *)

exception Type_error of string

(* w[0].toUpperCase() (a TypeError on an empty string) *)
let upper_first w =
  if Jstr.is_empty w then raise (Type_error "Cannot read properties of undefined (reading 'toUpperCase')")
  else upper (ch w 0)

let dashes_re = Js.re "^-|-$"
let default_try = v "esianrtolcdugmphbyfvkwzESIANRTOLCDUGMPHBYFVKWZ"

(* ---------------------------------------------------------------
   N-gram suggestions (Hunspell's ngsuggest, suggestmgr.cxx): for words
   further than one edit from those of the dictionary. Every root is scored
   by the n-grams it shares with the word; the best ones (max_roots) are
   expanded with the affixes that can match the word, the forms above a
   threshold kept (max_guesses), then ranked by a similarity (longest common
   subsequence, n-grams of 2 and 4 weighted). One pass over the roots: its
   cost grows with the dictionary, not with the distance. *)

let max_roots = 100
let max_guesses = 200

(* The number of n-grams (1 to n) of s1 found in s2, as Hunspell's ngram:
   weighted, those missing count against, more at the ends; mode `Longer: a
   s2 longer than s1 is worse; `Any: any difference of length is.
   grams.(j).(i): s1's j-gram at i, when s1 is the same for many calls *)
let grams_of s1 n = Array.init (n + 1) (fun j -> if j = 0 then [||] else Array.init (Int.max 0 (len s1 - j + 1)) (fun i -> slice ~start:i ~stop:(i + j) s1))

let ngram ?grams ?(weighted = false) ?(lowering = false) mode n s1 s2 =
  let l2 = len s2 and l1 = len s1 in
  if l2 = 0 then 0
  else begin
    let t = if lowering then lower s2 else s2 in
    let grams = match grams with Some g -> g | None -> grams_of s1 n in
    let score = ref 0 and j = ref 1 and stop = ref false in
    while not !stop && !j <= n do
      let ns = ref 0 in
      for i = 0 to l1 - !j do
        if index_of t grams.(!j).(i) >= 0 then incr ns
        else if weighted then begin
          decr ns;
          if i = 0 || i = l1 - !j then decr ns
        end
      done;
      score := !score + !ns;
      if !ns < 2 && not weighted then stop := true;
      incr j
    done;
    let d = match mode with `Longer -> l2 - l1 - 2 | `Any -> abs (l2 - l1) - 2 | `None -> 0 in
    !score - Int.max 0 d
  end

(* The length of the common start (the first character of s2 may be a
   capital) *)
let left_common s1 s2 =
  let a = ch s1 0 and b = ch s2 0 in
  if Jstr.is_empty a || not (Js.Str.equal a b || Js.Str.equal a (lower b)) then 0
  else begin
    let n = Int.min (len s1) (len s2) in
    let i = ref 1 in
    while !i < n && Js.Str.code_at s1 !i = Js.Str.code_at s2 !i do incr i done;
    !i
  end

(* The characters at the same places (s2 in lower case); and whether two
   differ, swapped *)
let common_positions s1 s2 =
  let t = lower s2 in
  let n = Int.min (len s1) (len t) in
  let num = ref 0 and diffs = ref [] in
  for i = 0 to n - 1 do
    if Js.Str.code_at s1 i = Js.Str.code_at t i then incr num else diffs := i :: !diffs
  done;
  let swap = match !diffs with
    | [ b; a ] when len s1 = len t ->
      Js.Str.code_at s1 a = Js.Str.code_at t b && Js.Str.code_at s1 b = Js.Str.code_at t a
    | _ -> false in
  !num, swap

(* The length of the longest common subsequence *)
let lcs s1 s2 =
  let m = len s1 and n = len s2 in
  let prev = Array.make (n + 1) 0 and cur = Array.make (n + 1) 0 in
  for i = 1 to m do
    let c = Js.Str.code_at s1 (i - 1) in
    for j = 1 to n do
      cur.(j) <- (if c = Js.Str.code_at s2 (j - 1) then prev.(j - 1) + 1 else Int.max prev.(j) cur.(j - 1))
    done;
    Array.blit cur 0 prev 0 (n + 1)
  done;
  prev.(n)

(* The affix rules by flag: (prefixes, suffixes) *)
let rules_by_flag t =
  match t.by_flag with
  | Some b -> b
  | None ->
    let index table =
      let h = Hashtbl.create 256 in
      Tbl.iter (fun _ rules -> List.iter (fun r ->
          Hashtbl.replace h r.flag ((match Hashtbl.find_opt h r.flag with Some l -> l | None -> []) @ [ r ])) rules) table;
      h in
    let b = index t.prefixes, index t.suffixes in
    t.by_flag <- Some b;
    b

(* A rule applied to a word: its prefix or suffix stripped (if the word has
   it), added, if the condition holds *)
let apply t ~prefix rule word =
  let n = len word and k = len rule.strip in
  if not ((n > k || (n = 0 && t.full_strip)) && rule.cond word) then None
  else if prefix then
    (if k = 0 || Js.Str.equal (slice ~stop:k word) rule.strip then Some (rule.add ^^ slice ~start:k word) else None)
  else if k = 0 || Js.Str.equal (slice ~start:(n - k) word) rule.strip then Some (slice ~stop:(n - k) word ^^ rule.add)
  else None

(* The forms of a root (Hunspell's expand_rootword): itself (unless it needs
   an affix), with its suffixes, then prefixes across them, then its
   prefixes; only the affixes the word bad has (at its end, its start) *)
let expand t root (flags : flags) bad =
  let prefixes, suffixes = rules_by_flag t in
  let lb = len bad in
  let fits ~prefix r =
    let k = len r.add in
    k = 0 || (lb > k && Js.Str.equal r.add (if prefix then slice ~stop:k bad else slice ~start:(lb - k) bad)) in
  let blocked r = has r.cont t.need_affix || has r.cont t.only_in_compound in
  let forms = ref [] in
  if not (has flags t.need_affix || has flags t.only_in_compound) then forms := [ root, false ];
  Array.iter (fun f ->
      List.iter (fun r ->
          if fits ~prefix:false r && not (blocked r) then
            Option.iter (fun w -> forms := (w, r.cross) :: !forms) (apply t ~prefix:false r root))
        (Option.value (Hashtbl.find_opt suffixes f) ~default:[]))
    flags;
  let suffixed = List.rev !forms in
  let crossed = ref [] in
  List.iter (fun (w, cross) ->
      if cross then
        Array.iter (fun f ->
            List.iter (fun r ->
                if r.cross && fits ~prefix:true r then
                  Option.iter (fun w -> crossed := w :: !crossed) (apply t ~prefix:true r w))
              (Option.value (Hashtbl.find_opt prefixes f) ~default:[]))
          flags)
    suffixed;
  let prefixed = ref [] in
  Array.iter (fun f ->
      List.iter (fun r ->
          if fits ~prefix:true r && not (blocked r) then
            Option.iter (fun w -> prefixed := w :: !prefixed) (apply t ~prefix:true r root))
        (Option.value (Hashtbl.find_opt prefixes f) ~default:[]))
    flags;
  List.map fst suffixed @ List.rev !crossed @ List.rev !prefixed

(* The best of a bounded list: (score, x) kept, the lowest replaced *)
let keep_best size =
  let scores = Array.init size (fun i -> -100 * (i + 1)) and items = Array.make size None in
  let low = ref (size - 1) in
  let add score x =
    if score > scores.(!low) then begin
      scores.(!low) <- score;
      items.(!low) <- Some x;
      for j = 0 to size - 1 do if scores.(j) < scores.(!low) then low := j done
    end in
  let sorted () =
    let l = ref [] in
    Array.iteri (fun i x -> Option.iter (fun x -> l := (scores.(i), x) :: !l) x) items;
    List.stable_sort (fun (a, _) (b, _) -> compare b a) (List.rev !l) in
  add, sorted

(* word: in lower case; the suggestions, best first *)
let ngram_suggest t word =
  let n = len word in
  if n = 0 || t.max_ngram = 0 then []
  else begin
    let grams3 = grams_of word 3 in
    (* The roots most like the word (the scan of the roots: an array, lowered
       once) *)
    let all = match t.roots with
      | Some a -> a
      | None ->
        let l = ref [] in
        Tbl.iter (fun root sets ->
            List.iter (fun (flags : flags) ->
                if not (has flags t.forbidden || has flags t.no_suggest || has flags t.only_in_compound) then
                  l := (lower root, root, flags) :: !l)
              sets)
          t.words;
        let a = Array.of_list (List.rev !l) in
        t.roots <- Some a;
        a in
    let add_root, roots = keep_best max_roots in
    Array.iter (fun (lowered, root, flags) ->
        add_root (ngram ~grams:grams3 `Longer 3 word lowered + left_common word root) (root, flags))
      all;
    (* The least score of a suggestion: that of the word with one character
       in four replaced, three ways *)
    let thresh =
      let s = ref 0 in
      for sp = 1 to 3 do
        let mw = Jstr.concat (List.mapi (fun k c -> if k >= sp && (k - sp) mod 4 = 0 then v "*" else c) (code_points word)) in
        s := !s + ngram ~lowering:true `Any n word mw
      done;
      !s / 3 - 1 in
    (* Their forms that may be the word *)
    let gramsn = grams_of word n in
    let add_guess, guesses = keep_best max_guesses in
    List.iter (fun (_, (root, flags)) ->
        List.iter (fun form ->
            let sc = ngram ~grams:gramsn ~lowering:true `Any n word form + left_common word form in
            if sc > thresh then add_guess sc form)
          (expand t root flags word))
      (roots ());
    (* Ranked by their similarity to the word *)
    let fact = if t.max_diff >= 0 then float (10 - t.max_diff) /. 5. else 1. in
    let exact = ref false in
    let ranked = List.filter_map (fun (_, g) ->
        if !exact then None
        else begin
          let gl = lower g in
          let l = len gl in
          let c = lcs word gl in
          if n = l && n = c then (exact := true; Some (2000, g)) (* the case only differs *)
          else begin
            let re = ngram ~weighted:true ~lowering:true `Any 2 word gl + ngram ~weighted:true ~lowering:true `Any 2 gl word in
            let num, swap = common_positions word gl in
            Some ((2 * c) - abs (n - l) + left_common word gl + (if num > 0 then 1 else 0) + (if swap then 10 else 0)
                  + ngram ~lowering:true `Any 4 word gl + re
                  + (if float re < float (n + l) *. fact then -1000 else 0), g)
          end
        end)
        (guesses ()) in
    let ranked = List.stable_sort (fun (a, _) (b, _) -> compare b a) ranked in
    (* The best ones: only the excellent if there are, at most max_ngram,
       not a suggestion already made with affixes *)
    let out = ref [] and same = ref false in
    List.iter (fun (score, g) ->
        if List.length !out < t.max_ngram && (not !same || score > 1000) then begin
          let skip =
            if score > 1000 then (same := true; false)
            else if score < -100 then (same := true; not (List.is_empty !out) || t.only_max_diff)
            else false in
          if not skip && not (List.exists (fun w -> index_of g w >= 0) !out) && check t g then out := !out @ [ g ]
        end)
      ranked;
    !out
  end

(* MAP (Hunspell's mapchars): the word with its characters replaced by
   those related to them (accents, in most dictionaries), everywhere, in
   all their combinations: f on each. Bounded: max_map checks (Hunspell: a
   quarter of a second). A character is replaced only by those of its case
   (the suggestions are recased). *)
let max_map = 2000

let map_related t word f =
  let map = t.map in
  let n = len word and budget = ref max_map in
  let same_case a b = Js.Str.equal (lower a) a = Js.Str.equal (lower b) b in
  let rec go wn acc =
    if !budget <= 0 then ()
    else if wn >= n then (decr budget; f (Jstr.concat (List.rev acc)))
    else begin
      let in_map = ref false in
      List.iter (fun group ->
          Array.iter (fun k ->
              let l = len k in
              if Js.Str.equal (slice ~start:wn ~stop:(wn + l) word) k then begin
                in_map := true;
                Array.iter (fun r -> if same_case r k then go (wn + l) (r :: acc)) group
              end)
            group)
        map;
      if not !in_map then go (wn + 1) (ch word wn :: acc)
    end in
  if n >= 2 && not (List.is_empty map) then go 0 []

(* The words of the dictionary written as word without its accents (é, ě,
   ů typed e, e, u; Unicode's decomposition): the word split into a prefix,
   a stem and a suffix by their texts without accents, the roots of that
   stem rebuilt with their affixes. Not the combinations of the accents (as
   MAP): bounded by the affixes that may match. f on each form (to check:
   the flags are not). *)
let unaccented_index t =
  match t.unaccented with
  | Some u -> u
  | None ->
    let key s = lower (Js.Str.base s) in
    let roots = Tbl.create 65536 in
    Tbl.iter (fun w _ -> let k = key w in Tbl.replace roots k (w :: Option.value (Tbl.find_opt roots k) ~default:[])) t.words;
    let index table =
      let h = Tbl.create 256 in
      Tbl.iter (fun add rules -> let k = key add in Tbl.replace h k (rules @ Option.value (Tbl.find_opt h k) ~default:[])) table;
      h in
    let u = { u_roots = roots; u_prefixes = index t.prefixes; u_suffixes = index t.suffixes } in
    t.unaccented <- Some u;
    u

let unaccented t word f =
  let u = unaccented_index t in
  let b = lower (Js.Str.base word) in
  let n = len b in
  let find tbl k = Option.value (Tbl.find_opt tbl k) ~default:[] in
  let base_of s = lower (Js.Str.base s) in
  for j = 0 to Int.min t.max_prefix (n - 1) do
    let prefixes = (if j = 0 then [ None ] else []) @ List.map Option.some (find u.u_prefixes (slice ~stop:j b)) in
    for k = 0 to Int.min t.max_suffix (n - j - 1) do
      let suffixes = (if k = 0 then [ None ] else []) @ List.map Option.some (find u.u_suffixes (slice ~start:(n - k) b)) in
      let middle = slice ~start:j ~stop:(n - k) b in
      List.iter (fun pre ->
          List.iter (fun suf ->
              let crossed = match pre, suf with Some p, Some s -> p.cross && s.cross | _ -> true in
              if crossed then begin
                let strip = function Some r -> base_of r.strip | None -> Jstr.empty in
                let stem = strip pre ^^ middle ^^ strip suf in
                List.iter (fun root ->
                    let form = match suf with None -> Some root | Some s -> apply t ~prefix:false s root in
                    let form = match pre, form with Some p, Some w -> apply t ~prefix:true p w | _, w -> w in
                    Option.iter (fun w -> if Js.Str.equal (base_of w) b then f w) form)
                  (find u.u_roots stem)
              end)
            suffixes)
        prefixes
    done
  done

let suggest t word =
  let word = convert t word in
  let out = Dynarray.create () and seen = Tbl.create 256 in
  let mem w = Tbl.mem seen w and see w = Tbl.replace seen w () in
  see word;
  let lw = lower word in
  let capitalized = Js.Str.equal (ch word 0) (upper_first word) && Js.Str.equal (slice ~start:1 word) (lower (slice ~start:1 word))
                    && not (Js.Str.equal lw word) in
  let all_caps = Js.Str.equal word (upper word) && not (Js.Str.equal lw word) in
  let recase w = if all_caps then upper w else if capitalized then upper_first w ^^ slice ~start:1 w else w in
  let add w =
    if Dynarray.length out >= max_suggestions * 3 || mem w then ()
    else begin
      see w;
      if good t w then Dynarray.add_last out w
    end in
  let base = if capitalized || all_caps then lw else word in
  (* The case *)
  add lw;
  add (upper_first word ^^ lower (slice ~start:1 word));
  (* MAP: related characters (accents) *)
  let mapped = Tbl.create 16 in
  let related w = let w = recase w in if not (mem w) then (add w; Tbl.replace mapped w ()) in
  unaccented t base related;
  map_related t base related;
  (* REP: the replacements of the dictionary *)
  List.iter (fun (from, to_) ->
      let i = ref (index_of base from) in
      while !i >= 0 do
        let w = Jstr.concat [ slice ~stop:!i base; to_; slice ~start:(!i + len from) base ] in
        if index_of w s_space >= 0 then begin
          if List.for_all (good t) (Jstr.cuts ~sep:s_space w) && not (mem w) then begin
            see w; Dynarray.add_last out (recase w)
          end
        end else add (recase w);
        i := index_of ~from:(!i + 1) base from
      done)
    t.rep;
  let chars = Js.chars base in
  let n = Array.length chars in
  let join a = Jstr.concat (Array.to_list a) in
  let sub a i j = Array.sub a i (j - i) in
  let replace i c = recase (join (Array.concat [ sub chars 0 i; [| c |]; sub chars (i + 1) n ])) in
  let at i s = recase (join (Array.concat [ sub chars 0 i; [| s |]; sub chars i n ])) in
  (* Neighbouring keys, and the characters to try in place *)
  let rows = Jstr.cuts ~sep:s_bar t.key in
  for i = 0 to n - 1 do
    List.iter (fun row ->
        let k = index_of row chars.(i) in
        if k >= 0 then
          List.iter (fun c -> if not (Jstr.is_empty c) then add (replace i c))
            [ (if k > 0 then ch row (k - 1) else Jstr.empty); ch row (k + 1) ])
      rows
  done;
  (* Two characters swapped, one taken out, one in more, one changed *)
  for i = 0 to n - 2 do
    let c = Array.copy chars in
    let x = c.(i) in
    c.(i) <- c.(i + 1);
    c.(i + 1) <- x;
    add (recase (join c))
  done;
  for i = 0 to n - 1 do add (recase (join (Array.append (sub chars 0 i) (sub chars (i + 1) n)))) done;
  let tries =
    let l = code_points (if Jstr.is_empty t.try_ then default_try else t.try_) in
    List.rev (List.fold_left (fun acc c -> if List.exists (Js.Str.equal c) acc then acc else c :: acc) [] l) in
  for i = 0 to n do List.iter (fun c -> add (at i c)) (tries @ [ s_quote; s_dash ]) done;
  for i = 0 to n - 1 do List.iter (fun c -> if not (Js.Str.equal c chars.(i)) then add (replace i c)) tries done;
  (* Two words *)
  for i = 1 to n - 1 do
    let a = join (sub chars 0 i) and b = join (sub chars i n) in
    if len a > 1 && len b > 1 && good t a && good t b then begin
      let w = Jstr.concat [ recase a; s_space; b ] in
      if not (mem w) then (see w; Dynarray.add_last out w)
    end
  done;
  (* Closest first: same first letter, then the length *)
  let first_lower w = lower (ch w 0) in
  (* (those of MAP first, as Hunspell) *)
  let score w =
    if Tbl.mem mapped w then -1.
    else (if Js.Str.equal (first_lower w) (first_lower word) then 0. else 2.)
         +. float (abs (len w - len word)) *. 0.5 +. (if index_of w s_space >= 0 then 1.5 else 0.) in
  (* (Trod with trod: the lowercase one) *)
  let lowers = Tbl.create 64 in
  Dynarray.iter (fun w -> Tbl.replace lowers w ()) out;
  let kept = List.filter (fun w ->
      not (Js.test dashes_re w)
      && not (not (Js.Str.equal w (lower w)) && Tbl.mem lowers (lower w) && not capitalized && not all_caps))
      (Dynarray.to_list out) in
  let scored = List.mapi (fun i w -> w, score w +. float i *. 0.001) kept in
  let sorted = List.stable_sort (fun (_, a) (_, b) -> compare a b) scored in
  match List.filteri (fun i _ -> i < max_suggestions) (List.map fst sorted) with
  | [] ->
    (* (nothing one edit away: the words most like it) *)
    List.map recase (List.filter (fun w -> not (mem w) && good t w) (ngram_suggest t base))
  | l -> l

(* The class of hunspell.js: new Hunspell(aff, dic), check, suggest *)
