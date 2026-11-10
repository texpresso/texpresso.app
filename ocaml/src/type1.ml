(* Type 1 fonts (PFB or PFA): encoding and glyph outlines.
   Reference: Adobe Type 1 Font Format.

   Outlines are arrays of commands in glyph units (usually 1000/em), y up.

   (A port of renderer/type1.js.) *)

type command = M of float * float | L of float * float
             | C of float * float * float * float * float * float
             | Q of float * float * float * float  (* (of OpenType outlines, fonts.ml) *)
             | Z

type t = {
  encoding : string array;
  units_per_em : float;   (* glyph units per em (from FontMatrix, normally 1000) *)
  outline : string -> command array option;
}

let standard_encoding = lazy begin
  let enc = Array.make 256 ".notdef" in
  let ascii = "space exclam quotedbl numbersign dollar percent ampersand quoteright \
               parenleft parenright asterisk plus comma hyphen period slash zero one two three \
               four five six seven eight nine colon semicolon less equal greater question at \
               A B C D E F G H I J K L M N O P Q R S T U V W X Y Z bracketleft backslash \
               bracketright asciicircum underscore quoteleft a b c d e f g h i j k l m n o p q \
               r s t u v w x y z braceleft bar braceright asciitilde" in
  List.iteri (fun i name -> enc.(32 + i) <- name) (String.split_on_char ' ' ascii);
  List.iter (fun (code, name) -> enc.(code) <- name) [
    161, "exclamdown"; 162, "cent"; 163, "sterling"; 164, "fraction"; 165, "yen";
    166, "florin"; 167, "section"; 168, "currency"; 169, "quotesingle";
    170, "quotedblleft"; 171, "guillemotleft"; 172, "guilsinglleft";
    173, "guilsinglright"; 174, "fi"; 175, "fl"; 177, "endash"; 178, "dagger";
    179, "daggerdbl"; 180, "periodcentered"; 182, "paragraph"; 183, "bullet";
    184, "quotesinglbase"; 185, "quotedblbase"; 186, "quotedblright";
    187, "guillemotright"; 188, "ellipsis"; 189, "perthousand"; 191, "questiondown";
    193, "grave"; 194, "acute"; 195, "circumflex"; 196, "tilde"; 197, "macron";
    198, "breve"; 199, "dotaccent"; 200, "dieresis"; 202, "ring"; 203, "cedilla";
    205, "hungarumlaut"; 206, "ogonek"; 207, "caron"; 208, "emdash"; 225, "AE";
    227, "ordfeminine"; 232, "Lslash"; 233, "Oslash"; 234, "OE"; 235, "ordmasculine";
    241, "ae"; 245, "dotlessi"; 248, "lslash"; 249, "oslash"; 250, "oe"; 251, "germandbls";
  ];
  enc
end

type bytes = Brr.Tarray.uint8
let get = Js.byte
let length = Brr.Tarray.length

let decrypt bytes key skip =
  let n = length bytes in
  let out = Brr.Tarray.create Brr.Tarray.Uint8 (max 0 (n - skip)) in
  let r = ref key in
  for i = 0 to n - 1 do
    let c = get bytes i in
    if i >= skip then Jv.Jarray.set (Brr.Tarray.to_jv out) (i - skip) (Jv.of_int ((c lxor (!r lsr 8)) land 0xff));
    r := ((c + !r) * 52845 + 22719) land 0xffff
  done;
  out

let concat parts =
  let out = Brr.Tarray.create Brr.Tarray.Uint8 (List.fold_left (fun n p -> n + length p) 0 parts) in
  ignore (List.fold_left (fun o p -> Brr.Tarray.set_tarray out ~dst:o p; o + length p) 0 parts);
  out

let hex_digit c = match c with
  | '0' .. '9' -> Some (Char.code c - 48) | 'a' .. 'f' -> Some (Char.code c - 87)
  | 'A' .. 'F' -> Some (Char.code c - 55) | _ -> None

(* Split into cleartext and (still encrypted) eexec portion. *)
let split_font bytes : (Jstr.t * bytes, string) result =
  if get bytes 0 = 0x80 then begin
    (* PFB: segments of [0x80, type, length (4 bytes, little endian)] *)
    let clear = ref [] and binary = ref [] and pos = ref 0 in
    let n = length bytes in
    while !pos + 6 <= n && get bytes !pos = 0x80 && get bytes (!pos + 1) <> 3 do
      let type_ = get bytes (!pos + 1) in
      let len = Int32.to_int (Int32.logor (Int32.of_int (get bytes (!pos + 2) lor (get bytes (!pos + 3) lsl 8)
                                                        lor (get bytes (!pos + 4) lsl 16)))
                                (Int32.shift_left (Int32.of_int (get bytes (!pos + 5))) 24)) in
      let seg = Brr.Tarray.sub ~start:(!pos + 6) ~stop:(!pos + 6 + len) bytes in
      if type_ = 1 && !binary = [] then clear := seg :: !clear else binary := seg :: !binary;
      pos := !pos + 6 + len
    done;
    Ok (Js.latin1 (concat (List.rev !clear)), concat (List.rev !binary))
  end else begin
    (* PFA: hexadecimal eexec section after "eexec" *)
    let text = Js.latin1 bytes in
    match Jstr.find_sub ~sub:(Jstr.v "eexec") text with
    | None -> Error "not a Type 1 font"
    | Some at ->
      let hex = Jstr.slice ~start:(at + 5) text
                |> Js.replace (Js.re ~flags:"g" {|\s+|}) ~by:""
                |> Js.replace (Js.re ~flags:"s" "0{64,}.*$") ~by:"" in
      let encrypted = Brr.Tarray.create Brr.Tarray.Uint8 (Jstr.length hex lsr 1) in
      let digit i = let c = Js.char_code hex i in if c >= 0 && c < 128 then hex_digit (Char.chr c) else None in
      for i = 0 to length encrypted - 1 do
        (* parseInt(hex.substr(2 * i, 2), 16), NaN as 0 *)
        let v = match digit (2 * i) with
          | None -> 0
          | Some a -> (match digit (2 * i + 1) with Some b -> 16 * a + b | None -> a) in
        Jv.Jarray.set (Brr.Tarray.to_jv encrypted) i (Jv.of_int v)
      done;
      Ok (Jstr.slice ~stop:at text, encrypted)
  end

let parse_encoding clear =
  if Js.test (Js.re {|\/Encoding\s+StandardEncoding\s+def|}) clear then Array.copy (Lazy.force standard_encoding)
  else begin
    let enc = Array.make 256 ".notdef" in
    let re = Js.re ~flags:"g" {|dup\s+(\d+)\s*\/([^\s/\[\]{}()<>]+)\s+put|} in
    let rec loop () = match Js.exec re clear with
      | None -> ()
      | Some m ->
        let code = Js.number (Option.get (Js.group m 1)) in
        if code < 256. then enc.(int_of_float code) <- Jstr.to_string (Option.get (Js.group m 2));
        loop () in
    loop ();
    enc
  end

(* Read count entries "<prefix> <len> RD <len bytes>" starting at pos. *)
let read_binary_entries text bytes pos count prefix =
  let re = Brr.Regexp.create ~flags:(Jstr.v "g") (Jstr.v (prefix ^ {|\s+(\d+)\s+\S+\s|})) in
  let entries = ref [] and pos = ref pos and i = ref 0 and stop = ref false in
  while not !stop && float !i < count do
    Brr.Regexp.set_last_index re !pos;
    (match Js.exec re text with
     | None -> stop := true
     | Some m ->
       let groups = Jv.Jarray.length (Jv.repr m) in
       let start = Brr.Regexp.Result.stop_index m in
       let len = int_of_float (Js.number (Option.get (Js.group m (groups - 1)))) in
       entries := (Option.get (Js.group m 1), Brr.Tarray.sub ~start ~stop:(start + len) bytes) :: !entries;
       pos := start + len);
    incr i
  done;
  List.rev !entries, !pos

(* The outline of a glyph *)
let outline char_strings subrs name =
  let path = ref [||] and np = ref 0 in
  let push c =
    if !np = Array.length !path then path := Array.append !path (Array.make (max 16 !np) Z);
    !path.(!np) <- c; incr np in
  let x = ref 0. and y = ref 0. and sbx = ref 0. in
  let flex = ref None in (* points collected during a flex sequence, the last first *)
  (* the operand stack (numbers; NaN for the values of JavaScript that were
     undefined), the PostScript stack (None: undefined) *)
  let stack = ref (Array.make 48 nan) and sn = ref 0 and ps_stack = ref [] in
  let done_ = ref false in
  let spush v =
    if !sn = Array.length !stack then stack := Array.append !stack (Array.make !sn nan);
    !stack.(!sn) <- v; incr sn in
  let spop () = if !sn = 0 then nan else (decr sn; !stack.(!sn)) in
  let s i = if i < !sn then !stack.(i) else nan in
  let move_to () = match !flex with
    | Some points -> flex := Some ((!x, !y) :: points)
    | None -> push (M (!x, !y)) in
  let std = Lazy.force standard_encoding in
  let subr n = Hashtbl.find_opt subrs (n +. 0.) (* (-0 is 0) *) in
  let rec run ?(dx = 0.) ?(dy = 0.) cs =
    let n = length cs in
    let byte i = if i < n then float (get cs i) else nan in
    let i = ref 0 and return = ref false in
    while not !return && !i < n && not !done_ do
      let v = get cs !i in
      incr i;
      if v >= 32 then begin
        if v <= 246 then spush (float (v - 139))
        else if v <= 250 then (spush (float ((v - 247) * 256) +. byte !i +. 108.); incr i)
        else if v <= 254 then (spush (-. float ((v - 251) * 256) -. byte !i -. 108.); incr i)
        else begin
          let b k = Int32.of_int (if !i + k < n then get cs (!i + k) else 0) in
          spush (Int32.to_float Int32.(logor (shift_left (b 0) 24) (logor (shift_left (b 1) 16)
                                                                       (logor (shift_left (b 2) 8) (b 3)))));
          i := !i + 4
        end
      end else begin
        let clear = ref true in
        (match v with
         | 1 | 3 -> () (* hstem, vstem *)
         | 4 -> y := !y +. spop (); move_to () (* vmoveto *)
         | 5 -> x := !x +. s 0; y := !y +. s 1; push (L (!x, !y)) (* rlineto *)
         | 6 -> x := !x +. s 0; push (L (!x, !y)) (* hlineto *)
         | 7 -> y := !y +. s 0; push (L (!x, !y)) (* vlineto *)
         | 8 -> (* rrcurveto *)
           let x1 = !x +. s 0 and y1 = !y +. s 1 in
           let x2 = x1 +. s 2 and y2 = y1 +. s 3 in
           x := x2 +. s 4; y := y2 +. s 5;
           push (C (x1, y1, x2, y2, !x, !y))
         | 9 -> push Z (* closepath *)
         | 10 -> (* callsubr *)
           (match subr (spop ()) with Some cs -> run cs | None -> ());
           clear := false (* keep the operand stack *)
         | 11 -> return := true; clear := false (* return *)
         | 12 ->
           let e = if !i < n then get cs !i else -1 in
           incr i;
           (match e with
            | 0 | 1 | 2 -> () (* dotsection, vstem3, hstem3 *)
            | 6 -> (* seac *)
              let asb = s 0 and adx = s 1 and ady = s 2 and bchar = s 3 and achar = s 4 in
              let glyph c = if Float.is_integer c && c >= 0. && c < 256. then
                  Hashtbl.find_opt char_strings std.(int_of_float c) else None in
              let base = glyph bchar and accent = glyph achar in
              let accent_dx = adx +. !sbx -. asb in
              sn := 0;
              (match base with Some b -> x := 0.; y := 0.; run b | None -> ());
              done_ := false;
              (match accent with
               | Some a ->
                 let start = !np in
                 x := 0.; y := 0.;
                 run a;
                 for k = start to !np - 1 do
                   !path.(k) <- (match !path.(k) with
                       | M (x, y) -> M (x +. accent_dx, y +. ady)
                       | L (x, y) -> L (x +. accent_dx, y +. ady)
                       | C (x1, y1, x2, y2, x, y) ->
                         C (x1 +. accent_dx, y1 +. ady, x2 +. accent_dx, y2 +. ady, x +. accent_dx, y +. ady)
                       | Q _ | Z as c -> c)
                 done
               | None -> ());
              done_ := true;
              return := true; clear := false
            | 7 -> sbx := s 0; x := !sbx +. dx; y := s 1 +. dy (* sbw *)
            | 12 -> (* div *)
              let b = spop () in let a = spop () in
              spush (a /. b); clear := false
            | 16 -> (* callothersubr *)
              let other = spop () in let count = spop () in
              (* stack.splice(stack.length - n, n) *)
              let len = !sn in
              let start = Js.to_integer (float len -. count) in
              let start = int_of_float (if start < 0. then Float.max 0. (float len +. start)
                                        else Float.min (float len) start) in
              let del = int_of_float (Float.min (Float.max 0. (Js.to_integer count)) (float (len - start))) in
              let args = Array.sub !stack start del in
              Array.blit !stack (start + del) !stack start (len - start - del);
              sn := len - del;
              let arg k = if k < Array.length args then Some args.(k) else None in
              if other = 1. then flex := Some []
              else if other = 0. && !flex <> None then begin
                (* reference point, then two curves *)
                let p = Array.of_list (List.rev (Option.get !flex)) in
                flex := None;
                if Array.length p >= 7 then begin
                  let (x1, y1), (x2, y2), (x3, y3) = p.(1), p.(2), p.(3) in
                  push (C (x1, y1, x2, y2, x3, y3));
                  let (x1, y1), (x2, y2), (x3, y3) = p.(4), p.(5), p.(6) in
                  push (C (x1, y1, x2, y2, x3, y3))
                end;
                ps_stack := arg 1 :: arg 2 :: !ps_stack
              end
              else if other = 3. then ps_stack := Some 3. :: !ps_stack
              else if other <> 2. then
                Array.iter (fun a -> ps_stack := Some a :: !ps_stack) (Array.of_list (List.rev (Array.to_list args)));
              clear := false
            | 17 -> (* pop *)
              (match !ps_stack with
               | v :: rest -> ps_stack := rest; spush (Option.value v ~default:0.)
               | [] -> spush 0.);
              clear := false
            | 33 -> x := s 0; y := s 1 (* setcurrentpoint *)
            | _ -> ())
         | 13 -> sbx := s 0; x := !sbx +. dx; y := dy (* hsbw *)
         | 14 -> done_ := true; return := true; clear := false (* endchar *)
         | 21 -> x := !x +. s 0; y := !y +. s 1; move_to () (* rmoveto *)
         | 22 -> x := !x +. s 0; move_to () (* hmoveto *)
         | 30 -> (* vhcurveto *)
           let x1 = !x and y1 = !y +. s 0 in
           let x2 = x1 +. s 1 and y2 = y1 +. s 2 in
           x := x2 +. s 3; y := y2;
           push (C (x1, y1, x2, y2, !x, !y))
         | 31 -> (* hvcurveto *)
           let x1 = !x +. s 0 and y1 = !y in
           let x2 = x1 +. s 1 and y2 = y1 +. s 2 in
           x := x2; y := y2 +. s 3;
           push (C (x1, y1, x2, y2, !x, !y))
         | _ -> ());
        if !clear then sn := 0
      end
    done in
  (match Hashtbl.find_opt char_strings name with Some cs -> run cs | None -> ());
  Array.sub !path 0 !np

let parse_type1 bytes : (t, string) result =
  match split_font bytes with
  | Error e -> Error e
  | Ok (clear, encrypted) ->
    let priv = decrypt encrypted 55665 4 in
    let text = Js.latin1 priv in
    let len_iv = match Js.exec (Js.re {|\/lenIV\s+(\d+)|}) text with
      | Some m -> int_of_float (Js.number (Option.get (Js.group m 1))) | None -> 4 in
    let decode cs = decrypt cs 4330 len_iv in
    let subrs = Hashtbl.create 256 and pos = ref 0 in
    (match Js.exec (Js.re {|\/Subrs\s+(\d+)|}) text with
     | Some at ->
       let entries, p = read_binary_entries text priv (Brr.Regexp.Result.start_index at)
           (Js.number (Option.get (Js.group at 1))) {|dup\s+(\d+)|} in
       (* (by number, as the indices of an array of JavaScript) *)
       List.iter (fun (i, cs) -> Hashtbl.replace subrs (Js.number i) (decode cs)) entries;
       pos := p
     | None -> ());
    let char_strings = Hashtbl.create 256 in
    let cs_re = Js.re ~flags:"g" {|\/CharStrings\s+(\d+)[^]*?begin|} in
    Brr.Regexp.set_last_index cs_re !pos;
    match Js.exec cs_re text with
    | None -> Error "Type 1 font without CharStrings"
    | Some cs_at ->
      let entries, _ = read_binary_entries text priv (Brr.Regexp.Result.stop_index cs_at)
          (Js.number (Option.get (Js.group cs_at 1))) {|\/([^\s/]+)|} in
      List.iter (fun (name, cs) -> Hashtbl.replace char_strings (Jstr.to_string name) (decode cs)) entries;
      let font_matrix = Option.map (fun m ->
          Array.map Js.number (Js.split (Js.re {|\s+|}) (Jstr.trim (Option.get (Js.group m 1)))))
          (Js.exec (Js.re {|\/FontMatrix\s*\[\s*([^\]]+)\]|}) clear) in
      let units_per_em = match font_matrix with
        | Some m when m.(0) <> 0. && not (Float.is_nan m.(0)) -> 1. /. m.(0)
        | _ -> 1000. in
      Ok { encoding = parse_encoding clear; units_per_em;
           outline = (fun name ->
               if Hashtbl.mem char_strings name then Some (outline char_strings subrs name) else None) }

let command_js = function
  | M (x, y) -> Jv.of_array Fun.id [| Jv.of_string "M"; Jv.of_float x; Jv.of_float y |]
  | L (x, y) -> Jv.of_array Fun.id [| Jv.of_string "L"; Jv.of_float x; Jv.of_float y |]
  | C (a, b, c, d, e, f) -> Jv.of_array Fun.id (Array.append [| Jv.of_string "C" |] (Array.map Jv.of_float [| a; b; c; d; e; f |]))
  | Q (a, b, c, d) -> Jv.of_array Fun.id (Array.append [| Jv.of_string "Q" |] (Array.map Jv.of_float [| a; b; c; d |]))
  | Z -> Jv.of_array Fun.id [| Jv.of_string "Z" |]

let exports =
  Jv.obj [|
    "parseType1", Jv.callback ~arity:1 (fun bytes ->
        match parse_type1 (Brr.Tarray.of_jv bytes) with
        | Error msg -> Jv.throw (Jstr.v msg)
        | Ok t -> Jv.obj [|
            "encoding", Jv.of_array Jv.of_string t.encoding;
            "unitsPerEm", Jv.of_float t.units_per_em;
            "outline", Jv.callback ~arity:1 (fun name ->
                match t.outline (Jv.to_string name) with
                | Some path -> Jv.of_array command_js path
                | None -> Jv.null);
          |]);
  |]
