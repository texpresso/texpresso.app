(* A spell checker reading Hunspell dictionaries (.aff and .dic), as
   LibreOffice and Firefox have them. The words are looked up, not
   expanded: a word is in the dictionary, or a root of it is with the
   affixes (prefix, suffix, both, or two suffixes) that make it, or it is a
   compound of such words. Suggestions are the words one edit away (the
   replacements of the dictionary, keys, characters to try), and splits in
   two words.

     let dict = Hunspell.create aff dic
     Hunspell.check dict word     (* true when the word is spelled right *)
     Hunspell.suggest dict word   (* words, best first *)

   What is left out: COMPOUNDRULE (en_US's ordinals: the words with digits
   are not checked), CHECKCOMPOUND* restrictions, morphology, n-gram
   suggestions.

   Text is in strings of JavaScript (offsets and lengths in UTF-16 units,
   as the dictionaries are read); flags are numbered as they are met.
   A line of the .aff missing a field (an affix without its text) takes it
   empty.

   (A port of ui/hunspell.js.) *)

let max_suggestions = 8

(* Tables of strings of JavaScript *)
module Tbl = Hashtbl.Make (struct
    type t = Jstr.t
    let equal = Js.Str.equal
    let hash = Js.Str.hash
  end)

let v = Jstr.v
let len = Js.Str.length
let ch = Js.Str.char_at (* s[i], "" out of it *)
let slice ?(start = 0) ?stop s = match stop with Some e -> Js.Str.slice s start e | None -> Js.Str.slice_from s start
let lower = Js.Str.lower
let upper = Js.Str.upper
let ( ^^ ) = Js.Str.append
let index_of ?(from = 0) s sub = Js.Str.index_of s sub from
module Jstr = struct include Jstr let equal = Js.Str.equal end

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
let s_backslash = v "\\"
let s_open_ = v "["
let s_dash = v "-"
let s_comma = v ","
let s_quote = v "'"
let s_hash = v "#"
let s_undefined_ = v "undefined"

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

type t = {
  mutable flag_type : string;
  mutable aliases : Jstr.t list array option; (* AF: the flag sets by number *)
  prefixes : rule list Tbl.t;               (* affix text → rules, in order *)
  suffixes : rule list Tbl.t;
  mutable max_prefix : int;
  mutable max_suffix : int;
  mutable rep : (Jstr.t * Jstr.t) list;
  mutable iconv : (Jstr.t * Jstr.t) list;
  mutable key : Jstr.t;
  mutable try_ : Jstr.t;
  mutable ignore : Jstr.t list option;      (* code points *)
  mutable compound_min : int;
  mutable full_strip : bool;
  numbers : int Tbl.t;                      (* flag → its number *)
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
  | Some ignore -> Jstr.concat (List.filter (fun c -> not (List.exists (Jstr.equal c) ignore)) (code_points s))

(* The condition of an affix rule ([abc], [^abc], ., letters) as a test of
   the root: at its start for a prefix, at its end for a suffix *)
type part = Any of Jstr.t list | Not of Jstr.t list | Dot

let condition cond prefix =
  if Jstr.equal cond s_dot then fun _ -> true
  else begin
    let parts = Dynarray.create () in
    let n = len cond and i = ref 0 and stop = ref false in
    while not !stop && !i < n do
      let c = ch cond !i in
      if Jstr.equal c s_open_ then begin
        let j = index_of ~from:!i cond s_close in
        if j < 0 then stop := true
        else begin
          let body = slice ~start:(!i + 1) ~stop:j cond in
          Dynarray.add_last parts (if Jstr.equal (ch body 0) s_caret then Not (code_points (slice ~start:1 body))
                                   else Any (code_points body));
          i := j + 1
        end
      end else begin
        Dynarray.add_last parts (if Jstr.equal c s_dot then Dot else Any [ c ]);
        incr i
      end
    done;
    let parts = Dynarray.to_array parts in
    let n = Array.length parts in
    let test p c = match p with
      | Dot -> true
      | Any l -> List.exists (Jstr.equal c) l
      | Not l -> not (List.exists (Jstr.equal c) l) in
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
  let special = Hashtbl.create 16 in
  let i = ref 0 in
  while !i < n_lines do
    let line = Js.replace bom_re ~by:"" lines.(!i) in
    if not (Jstr.is_empty line) && not (Jstr.equal (ch line 0) s_hash) then begin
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
          if not (Jstr.equal (List.hd g) (v cmd)) then (decr i; stop := true)
          else begin
            let strip = Option.value (nth g 2) ~default:Jstr.empty in
            let strip = if Jstr.equal strip s_zero then Jstr.empty else strip in
            let add = Option.value (nth g 3) ~default:Jstr.empty in
            let cond = Option.value (nth g 4) ~default:s_dot in
            let add, cont = match index_of add s_slash with
              | slash when slash >= 0 -> slice ~stop:slash add, parse_flags t (Some (slice ~start:(slash + 1) add))
              | _ -> add, [] in
            let add = if Jstr.equal add s_zero then Jstr.empty else add in
            let add = strip_ignored t add in
            let rule = { flag = (match name with Some n -> number t n | None -> undefined);
                         cross = (match cross with Some c -> Jstr.equal c s_yes | None -> false);
                         strip; add; cont = set_of t cont; cond = condition cond prefix } in
            let table = if prefix then t.prefixes else t.suffixes in
            Tbl.replace table add ((match Tbl.find_opt table add with Some l -> l | None -> []) @ [ rule ]);
            if prefix then t.max_prefix <- max t.max_prefix (len add) else t.max_suffix <- max t.max_suffix (len add);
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
            if not (Jstr.equal (List.hd g) (v cmd)) then (decr i; stop := true)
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
      | "KEY" -> Option.iter (fun k -> t.key <- k) (arg 1)
      | "TRY" -> t.try_ <- Option.value (arg 1) ~default:Jstr.empty
      | "IGNORE" -> t.ignore <- Some (code_points (Option.value (arg 1) ~default:Jstr.empty))
      | "COMPOUNDMIN" ->
        let n = Js.number (Option.value (arg 1) ~default:s_undefined_) in
        t.compound_min <- max 1 (if Float.is_nan n || n = 0. then 3 else int_of_float n)
      | ("NEEDAFFIX" | "PSEUDOROOT" | "FORBIDDENWORD" | "KEEPCASE" | "ONLYINCOMPOUND" | "COMPOUNDFLAG"
        | "COMPOUNDBEGIN" | "COMPOUNDMIDDLE" | "COMPOUNDEND" | "COMPOUNDPERMITFLAG" | "NOSUGGEST" | "CIRCUMFIX") as cmd ->
        Hashtbl.replace special (if cmd = "PSEUDOROOT" then "NEEDAFFIX" else cmd)
          (match parse_flags t (arg 1) with f :: _ -> number t f | [] -> undefined)
      | _ -> ()
    end;
    incr i
  done;
  let flag name = Option.value (Hashtbl.find_opt special name) ~default:undefined in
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
    if not (Jstr.is_empty line) && not (Jstr.equal (ch line 0) s_tab) then begin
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
    rep = []; iconv = []; key = v "qwertyuiop|asdfghjkl|zxcvbnm"; try_ = Jstr.empty; ignore = None; compound_min = 3;
    full_strip = false; numbers = Tbl.create 256; words = Tbl.create 65536;
    cache = Tbl.create 1024; need_affix = undefined; forbidden = undefined; keep_case = undefined;
    only_in_compound = undefined; no_suggest = undefined; any = undefined; begin_ = undefined; middle = undefined;
    end_ = undefined; compounds = false;
  } in
  parse_aff t aff;
  parse_dic t dic;
  t

(* The flag sets of a word of the dictionary *)
let entries t word = match Tbl.find_opt t.words word with Some l -> l | None -> []

(* ---------------------------------------------------------------
   Checking *)

let convert t word =
  let word = List.fold_left (fun w (from, to_) -> Jstr.concat ~sep:to_ (Jstr.cuts ~sep:from w)) word t.iconv in
  strip_ignored t word

let forbidden_word t word = t.forbidden <> undefined && List.exists (fun s -> has s t.forbidden) (entries t word)

(* (root, rule) for the suffixes the word may end with *)
let suffix_roots t word f =
  let n = len word in
  for k = 0 to min t.max_suffix (n - (if t.full_strip then 0 else 1)) do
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
  for k = 0 to min t.max_prefix (n - (if t.full_strip then 0 else 1)) do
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
    && (rules <> [] || not (has s t.need_affix))
    && (mode <> None || not (has_ s t.only_in_compound rules))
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

let flag_names t = lazy (let a = Array.make (Tbl.length t.numbers) Jstr.empty in
                          Tbl.iter (fun f n -> a.(n) <- f) t.numbers; a)

let find t ?mode word =
  let key = match mode with
    | None -> word
    | Some m ->
      let names = Lazy.force (flag_names t) in
      Jstr.concat ~sep:s_nul (word :: List.map (fun f -> if f >= 0 then names.(f) else s_undefined_) m) in
  match Tbl.find_opt t.cache key with
  | Some r -> r
  | None ->
    if Tbl.length t.cache > 50000 then Tbl.reset t.cache;
    let found = find_new t word mode in
    Tbl.replace t.cache key found;
    found

(* The word made of words that compound (COMPOUNDFLAG, or BEGIN, MIDDLE and
   END), from its part number index *)
let rec compound_of t word index depth =
  if depth > 6 then false
  else begin
    let min_ = t.compound_min and n = len word in
    let defined = List.filter (fun f -> f <> undefined) in
    let rec go i =
      if i > n - min_ then false
      else begin
        let head = slice ~stop:i word and rest = slice ~start:i word in
        let modes = defined [ t.any; (if index = 0 then t.begin_ else t.middle) ] in
        if modes = [] || find t ~mode:modes head = None then go (i + 1)
        else begin
          let last = defined [ t.any; t.end_ ] in
          if last <> [] && find t ~mode:last rest <> None then true
          else begin
            (* (the rest capitalized in the dictionary: German nouns) *)
            let cap = upper (ch rest 0) ^^ slice ~start:1 rest in
            if last <> [] && not (Jstr.equal cap rest) && find t ~mode:last cap <> None then true
            else if compound_of t rest (index + 1) (depth + 1) then true
            else if not (Jstr.equal cap rest) && compound_of t cap (index + 1) (depth + 1) then true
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
    if Jstr.equal word cap && not (Jstr.equal lw word) then lookup ~recased:true t lw
    else if Jstr.equal word (upper word) && not (Jstr.equal lw word) then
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

let suggest t word =
  let word = convert t word in
  let out = Dynarray.create () and seen = Tbl.create 256 in
  let mem w = Tbl.mem seen w and see w = Tbl.replace seen w () in
  see word;
  let lw = lower word in
  let capitalized = Jstr.equal (ch word 0) (upper_first word) && Jstr.equal (slice ~start:1 word) (lower (slice ~start:1 word))
                    && not (Jstr.equal lw word) in
  let all_caps = Jstr.equal word (upper word) && not (Jstr.equal lw word) in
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
    List.rev (List.fold_left (fun acc c -> if List.exists (Jstr.equal c) acc then acc else c :: acc) [] l) in
  for i = 0 to n do List.iter (fun c -> add (at i c)) (tries @ [ s_quote; s_dash ]) done;
  for i = 0 to n - 1 do List.iter (fun c -> if not (Jstr.equal c chars.(i)) then add (replace i c)) tries done;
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
  let score w = (if Jstr.equal (first_lower w) (first_lower word) then 0. else 2.)
                +. float (abs (len w - len word)) *. 0.5 +. (if index_of w s_space >= 0 then 1.5 else 0.) in
  (* (Trod with trod: the lowercase one) *)
  let lowers = Tbl.create 64 in
  Dynarray.iter (fun w -> Tbl.replace lowers w ()) out;
  let kept = List.filter (fun w ->
      not (Js.test dashes_re w)
      && not (not (Jstr.equal w (lower w)) && Tbl.mem lowers (lower w) && not capitalized && not all_caps))
      (Dynarray.to_list out) in
  let scored = List.mapi (fun i w -> w, score w +. float i *. 0.001) kept in
  let sorted = List.stable_sort (fun (_, a) (_, b) -> compare a b) scored in
  List.filteri (fun i _ -> i < max_suggestions) (List.map fst sorted)

(* The class of hunspell.js: new Hunspell(aff, dic), check, suggest *)
let exports =
  let constructor = Jv.callback ~arity:2 (fun aff dic ->
      let t = create (Jv.to_jstr aff) (Jv.to_jstr dic) in
      Jv.obj [|
        "_ml", Jv.repr t;
        "check", Jv.callback ~arity:1 (fun w -> Jv.of_bool (check t (Jv.to_jstr w)));
        "suggest", Jv.callback ~arity:1 (fun w ->
            try Jv.of_list Jv.of_jstr (suggest t (Jv.to_jstr w))
            with Type_error m -> Jv.throw ~name:(Jstr.v "TypeError") (Jstr.v m));
      |]) in
  Jv.obj [| "Hunspell", constructor |]
