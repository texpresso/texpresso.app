(* Color spaces, functions and shadings of PDF code (sh operator and shading
   patterns), drawn with canvas gradients (see dvi_paint.c in texpresso,
   which delegates them to MuPDF).

   Supported: axial (type 2) and radial (type 3) shadings, with sampled
   (type 0, uncompressed), exponential (type 2) and stitching (type 3)
   functions.

   (A port of renderer/shading.js.) *)

open Pdfobj

let warned = Hashtbl.create 16
let warn_once message =
  if not (Hashtbl.mem warned message) then begin
    Hashtbl.replace warned message ();
    Brr.Console.warn [Jstr.v ("renderer: " ^ message)]
  end

let device_spaces = ["DeviceGray", 1.; "G", 1.; "CalGray", 1.; "DeviceRGB", 3.; "RGB", 3.; "CalRGB", 3.;
                     "DeviceCMYK", 4.; "CMYK", 4.]

(* A color space: n components; pattern for /Pattern and [/Pattern base],
   base being then the space of uncolored patterns *)
type cs = { n : float; pattern : bool; subtractive : bool; base : cs option; to_rgb : float array -> float array }

let black _ = [| 0.; 0.; 0. |]

(* c.slice(0, n) *)
let take n c =
  let n = Js.to_integer n in
  let len = Array.length c in
  let k = if n < 0. then max 0 (len + int_of_float (Float.max n (-. float len))) else int_of_float (Float.min n (float len)) in
  Array.sub c 0 k

let device_space n = { n; pattern = false; subtractive = false; base = None; to_rgb = (fun c -> Color.components_to_rgb (take n c)) }

(* data.charCodeAt(i) || 0, of byte strings *)
let byte_at data i =
  let i = Js.to_integer i in
  if i >= 0. && i < float (String.length data) then float (Char.code data.[int_of_float i]) else 0.

let rec load_color_space store ?resources cs =
  match resolve store (Some cs) with
  | Name name ->
    if name = "Pattern" then { n = 0.; pattern = true; subtractive = false; base = None; to_rgb = black }
    else (match List.assoc_opt name device_spaces with
        | Some n -> device_space n
        | None ->
          (* A name of the resources *)
          let named = match resources with
            | Some r -> get_entry store (get_entry store r "ColorSpace") name
            | None -> Null in
          if truthy named then load_color_space store named
          else (warn_once ("unknown color space " ^ name); device_space 1.))
  | Array a as cs when Dynarray.length a > 0 ->
    let el i = Option.value (nth cs i) ~default:Null in
    let family = match resolve store (nth cs 0) with Name n -> Some n | _ -> None in
    (match family with
     | Some "Pattern" ->
       let base = if Dynarray.length a > 1 then Some (load_color_space store ?resources (el 1)) else None in
       { n = (match base with Some b -> b.n | None -> 0.); pattern = true; subtractive = false; base;
         to_rgb = (match base with Some b -> b.to_rgb | None -> black) }
     | Some "CalRGB" -> device_space 3.
     | Some "CalGray" -> device_space 1.
     | Some "Lab" -> device_space 3. (* TODO *)
     | Some "ICCBased" ->
       let n = match get_entry store (el 1) "N" with Null -> 3. | v -> to_number v in
       device_space n
     | Some ("Separation" | "DeviceN" as family) ->
       let names = resolve store (nth cs 1) in
       let n = if family = "Separation" then 1. else if is_array names then length names else 1. in
       let alt = load_color_space store ?resources (el 2) in
       let tint = el 3 in
       { n; pattern = false; subtractive = true; base = None;
         to_rgb = (fun c -> alt.to_rgb (eval_function store tint c)) }
     | Some "Indexed" ->
       let base = load_color_space store ?resources (el 1) in
       let bytes = match resolve store (nth cs 3) with
         | Str b -> b | Dict { stream = Some s; _ } -> s | _ -> "" in
       { n = 1.; pattern = false; subtractive = false; base = None;
         to_rgb = (fun c ->
             let i = Js.round (if Array.length c > 0 then c.(0) else nan) *. base.n in
             let comps = ref [] and j = ref 0. in
             while !j < base.n do comps := byte_at bytes (i +. !j) /. 255. :: !comps; j := !j +. 1. done;
             base.to_rgb (Array.of_list (List.rev !comps))) }
     | Some f when List.mem_assoc f device_spaces -> device_space (List.assoc f device_spaces)
     | _ -> warn_once "unsupported color space"; device_space 1.)
  | _ -> warn_once "unsupported color space"; device_space 1.

(* Evaluate a function (or an array of 1-output functions) at the inputs x *)
and eval_function store fn (x : float array) : float array =
  match resolve store (Some fn) with
  | Array a -> Array.concat (List.map (fun f -> eval_function store f x) (Dynarray.to_list a))
  | Dict dict ->
    let get key = resolve store (Pdfobj.get dict key) in
    let or_ v d = match v with Null -> d | v -> v in
    let floats l = Array (Dynarray.of_list (List.map (fun f -> Num f) l)) in
    let domain = or_ (get "Domain") (floats [0.; 1.]) in
    let x = Array.mapi (fun i v -> Float.min (num ~d:1. (nth domain (2 * i + 1))) (Float.max (num (nth domain (2 * i))) v)) x in
    let x0 = if Array.length x > 0 then x.(0) else nan in
    let out = match get "FunctionType" with
      | Num 0. -> sampled store dict get x
      | Num 2. ->
        let c0 = or_ (get "C0") (floats [0.]) and c1 = or_ (get "C1") (floats [1.]) in
        let n = num ~d:1. (Some (get "N")) in
        let t = Float.pow x0 n in
        (match c0 with
         | Array c0 -> Array.mapi (fun i v -> let v = to_number v in v +. t *. (num (nth c1 i) -. v)) (Dynarray.to_array c0)
         | _ -> Jv.throw ~name:(Jstr.v "TypeError") (Jstr.v "c0.map is not a function"))
      | Num 3. ->
        let fns = or_ (get "Functions") (floats []) and bounds = or_ (get "Bounds") (floats []) in
        let encode = or_ (get "Encode") (floats []) in
        let t = x0 in
        (* (bounds.length: undefined for other values, which k never equals) *)
        let nb = match bounds with Array b -> Dynarray.length b | _ -> 0 in
        let bound k = match nth bounds k with Some v -> to_number v | None -> nan in
        let k = ref 0 in
        while !k < nb && t >= bound !k do incr k done;
        let k = !k in
        let lo = if k = 0 then num (nth domain 0) else bound (k - 1) in
        let hi = if k = nb && is_array bounds then num ~d:1. (nth domain 1) else bound k in
        let e0 = num (nth encode (2 * k)) and e1 = num ~d:1. (nth encode (2 * k + 1)) in
        let u = if hi = lo then e0 else e0 +. (t -. lo) *. (e1 -. e0) /. (hi -. lo) in
        eval_function store (Option.value (nth fns k) ~default:Null) [| u |]
      | v ->
        warn_once ("unsupported function type " ^ text v);
        [| x0 |] in
    (match get "Range" with
     | range when truthy range ->
       Array.mapi (fun i v -> Float.min (num ~d:1. (nth range (2 * i + 1))) (Float.max (num (nth range (2 * i))) v)) out
     | _ -> out)
  | _ -> x

(* Sampled function, 1 input only (shadings), uncompressed data *)
and sampled _store (dict : dict) get x =
  let or_ v d = match v with Null -> d | v -> v in
  let floats l = Array (Dynarray.of_list (List.map (fun f -> Num f) l)) in
  let size = or_ (get "Size") (floats [2.]) and bps = num ~d:8. (Some (get "BitsPerSample")) in
  let range = or_ (get "Range") (floats [0.; 1.]) in
  let n = length range /. 2. in
  let data = Option.value dict.stream ~default:"" in
  if truthy (get "Filter") then begin
    warn_once "compressed sampled functions are not supported";
    Array.make (int_of_float n) 0.
  end else begin
    let domain = or_ (get "Domain") (floats [0.; 1.]) in
    let size0 = match nth size 0 with Some v -> to_number v | None -> nan in
    let encode = or_ (get "Encode") (floats [0.; size0 -. 1.]) in
    let decode = or_ (get "Decode") range in
    let max = Float.pow 2. bps -. 1. in
    (* (ToInt32, as js_of_ocaml converts) *)
    let int32 f = Int32.to_int (Int32.of_float f) in
    let sample i j =
      let bit = (i *. n +. j) *. bps in
      let v = ref 0. and b = ref 0. in
      while !b < bps do
        let p = int32 (bit +. !b) in
        v := !v *. 2. +. float ((int_of_float (byte_at data (float (p asr 3))) asr (7 - (p land 7))) land 1);
        b := !b +. 1.
      done;
      !v in
    let d0 = num (nth domain 0) and d1 = num ~d:1. (nth domain 1) in
    let e0 = num (nth encode 0) and e1 = num (nth encode 1) in
    let span = d1 -. d0 in
    let e = e0 +. ((if Array.length x > 0 then x.(0) else nan) -. d0) *. (e1 -. e0) /. (if span = 0. || Float.is_nan span then 1. else span) in
    let e = Float.min (size0 -. 1.) (Float.max 0. e) in
    let i0 = Float.floor e in
    let i1 = Float.min (size0 -. 1.) (i0 +. 1.) and f = e -. i0 in
    let out = ref [] and j = ref 0. in
    while !j < n do
      let s = sample i0 !j *. (1. -. f) +. sample i1 !j *. f in
      let jj = int_of_float !j in
      out := num (nth decode (2 * jj)) +. s *. (num ~d:1. (nth decode (2 * jj + 1)) -. num (nth decode (2 * jj))) /. max :: !out;
      j := !j +. 1.
    done;
    Array.of_list (List.rev !out)
  end

let samples = 64
let big = 1e4

(* Paint a shading on ctx, whose transform maps the shading space. The area
   to paint is limited by the current clip (and the BBox of the shading).
   recolor maps its colors (CSS), for dark pages. *)
let paint_shading ?(recolor = Fun.id) ctx store shading =
  match resolve store (Some shading) with
  | Dict sh ->
    let get key = resolve store (Pdfobj.get sh key) in
    let type_ = get "ShadingType" in
    if type_ <> Num 2. && type_ <> Num 3. then
      warn_once ("unsupported shading type " ^ text type_)
    else begin
      let cs = load_color_space store (match get "ColorSpace" with Null -> Name "DeviceRGB" | v -> v) in
      let floats_or v d = match v with Null -> d | Array a -> Array.map (fun v -> num (Some v)) (Dynarray.to_array a)
                                     | _ -> Jv.throw ~name:(Jstr.v "TypeError") (Jstr.v "map is not a function") in
      let coords = floats_or (get "Coords") [||] in
      let domain = floats_or (get "Domain") [| 0.; 1. |] in
      let at a i = if i < Array.length a then a.(i) else nan in
      let t0 = at domain 0 and t1 = at domain 1 in
      let extend = match get "Extend" with Null -> Array (Dynarray.of_list [Bool false; Bool false]) | v -> v in
      let extended i = match nth extend i with Some v -> truthy v | None -> false in
      let fn = get "Function" in
      let color t = recolor (Jstr.v (Color.css_color (cs.to_rgb (eval_function store fn [| t |])))) in
      Canvas.save ctx;
      (match get "BBox" with
       | Array a as bbox when Dynarray.length a = 4 ->
         let b = Array.init 4 (fun i -> num (nth bbox i)) in
         Canvas.begin_path ctx;
         Canvas.rect ctx b.(0) b.(1) (b.(2) -. b.(0)) (b.(3) -. b.(1));
         Canvas.clip ctx
       | _ -> ());
      Canvas.begin_path ctx;
      let c = at coords in
      let gradient =
        if type_ = Num 2. then begin
          let x0 = c 0 and y0 = c 1 and x1 = c 2 and y1 = c 3 in
          let g = Canvas.create_linear_gradient ctx x0 y0 x1 y1 in
          (* The band between the lines perpendicular to the axis, extended *)
          let dx = x1 -. x0 and dy = y1 -. y0 in
          let len = let h = Float.hypot dx dy in if h = 0. || Float.is_nan h then 1. else h in
          let big = big *. Float.max 1. (1. /. len) in
          let s0 = if extended 0 then -. big else 0. and s1 = if extended 1 then 1. +. big else 1. in
          let p s u = (x0 +. s *. dx -. u *. dy, y0 +. s *. dy +. u *. dx) in
          let (x, y) = p s0 (-. big) in Canvas.move_to ctx x y;
          let (x, y) = p s1 (-. big) in Canvas.line_to ctx x y;
          let (x, y) = p s1 big in Canvas.line_to ctx x y;
          let (x, y) = p s0 big in Canvas.line_to ctx x y;
          Canvas.close_path ctx;
          g
        end else begin
          let x0 = c 0 and y0 = c 1 and r0 = c 2 and x1 = c 3 and y1 = c 4 and r1 = c 5 in
          let g = Canvas.create_radial_gradient ctx x0 y0 (Float.max 0. r0) x1 y1 (Float.max 0. r1) in
          (* Without extension, only between the circles (assuming one
             contains the other, as in pgf shadings) *)
          let outer, inner = if r1 >= r0 then (x1, y1, r1, extended 1), (x0, y0, r0, extended 0)
            else (x0, y0, r0, extended 0), (x1, y1, r1, extended 1) in
          let (ox, oy, orad, oext) = outer and (ix, iy, irad, iext) = inner in
          if oext then
            Canvas.rect ctx (-. big *. (1. +. orad)) (-. big *. (1. +. orad)) (2. *. big *. (1. +. orad)) (2. *. big *. (1. +. orad))
          else Canvas.arc ctx ox oy orad 0. (2. *. Float.pi);
          if not iext && irad > 0. then begin
            Canvas.move_to ctx (ix +. irad) iy;
            Canvas.arc ctx ix iy irad 0. (2. *. Float.pi)
          end;
          g
        end in
      for i = 0 to samples do
        Canvas.add_color_stop gradient (float i /. float samples) (color (t0 +. (t1 -. t0) *. float i /. float samples))
      done;
      Canvas.set_fill_style ctx gradient;
      Canvas.fill ~rule:"evenodd" ctx;
      Canvas.restore ctx
    end
  | _ -> ()

(* For the tests: on the store made by specials, every named object as a
   function, a color space and a shading (on contexts of new_ctx ()) *)
let testing =
  Jv.obj [| "run", Jv.callback ~arity:2 (fun specials new_ctx ->
      let s = Pdfobj.create () in
      Array.iter (fun sp ->
          let args = Js.to_bytes (Jv.to_jstr (Jv.Jarray.get sp 1)) in
          match Jv.to_string (Jv.Jarray.get sp 0) with
          | "obj" -> Pdfobj.obj s args | "put" -> Pdfobj.put s args | "stream" -> Pdfobj.stream s args | _ -> ())
        (Jv.to_array Fun.id specials);
      let names = List.sort compare (Hashtbl.fold (fun k _ acc -> k :: acc) s.names []) in
      let floats = Jv.of_array Jv.of_float in
      let guard f = try f () with Jv.Error e -> Jv.of_string ("error " ^ Jstr.to_string (Jv.Error.name e)) in
      Jv.of_list (fun name ->
          let v = Pdfobj.lookup_name s name in
          let at = [| 0.; 0.25; 0.5; 1.; -1.; 2.; nan |] in
          let fn = guard (fun () -> Jv.of_array (fun t -> floats (eval_function s v [| t; t /. 2. |])) at) in
          let cs = guard (fun () ->
              let cs = load_color_space s ~resources:(Dict s.page_resources) v in
              Jv.of_list Fun.id [Jv.of_float cs.n; Jv.of_bool cs.pattern; Jv.of_bool cs.subtractive;
                                 Jv.of_array (fun t -> floats (cs.to_rgb [| t; 1. -. t; t; 0.5 |])) at]) in
          let ctx = Jv.apply new_ctx [||] in
          let sh = guard (fun () -> paint_shading ctx s v; Jv.get ctx "log") in
          Jv.of_list Fun.id [Jv.of_jstr (Js.of_bytes name); fn; cs; sh])
        names) |]
