(* (A port of renderer/images.js.) *)

type bytes = Brr.Tarray.uint8

(* A drawable (ImageBitmap, canvas) covering the rectangle (x, y, width,
   height) of the image space *)
type drawable = { source : Canvas.image; x : float; y : float; width : float; height : float }

type kind = Raster | Pdf
type box = { kind : kind; bx : float; by : float; bwidth : float; bheight : float }

type opened = Raster_image of drawable | Pdf_document of Pdfjs.document

(* Resolution in bp per pixel along x and y, from PNG pHYs or JPEG JFIF. *)
let raster_density bytes =
  let module V = Brr.Tarray.Data_view in
  let view = V.of_buffer ~byte_offset:(Brr.Tarray.byte_offset bytes) ~byte_length:(Brr.Tarray.byte_length bytes)
      (Brr.Tarray.buffer bytes) in
  let n = Brr.Tarray.length bytes in
  let u32 p = let f = Int32.to_float (V.get_uint32_be view p) in if f < 0. then f +. 4294967296. else f in
  let per_meter ppm = if ppm = 0. then 1. else 72. /. 0.0254 /. ppm in
  let b i = Js.byte bytes i in
  let result = ref None in
  if u32 0 = 2303741511. (* PNG *) then begin
    let pos = ref 8 and stop = ref false in
    while not !stop && !pos + 12 <= n do
      let len = u32 !pos and type_ = u32 (!pos + 4) in
      if type_ = 1883789683. (* pHYs *) && b (!pos + 16) = 1 then begin
        result := Some (per_meter (u32 (!pos + 8)), per_meter (u32 (!pos + 12))); stop := true
      end
      else if type_ = 1229209940. (* IDAT *) then stop := true
      else pos := !pos + 12 + int_of_float len
    done
  end else if V.get_uint16_be view 0 = 0xffd8 then begin (* JPEG *)
    let pos = ref 2 and stop = ref false in
    while not !stop && !pos + 4 <= n && b !pos = 0xff do
      let marker = b (!pos + 1) and len = V.get_uint16_be view (!pos + 2) in
      if marker = 0xe0 && u32 (!pos + 4) = 1246120262. (* JFIF *) then begin
        let units = b (!pos + 11) in
        let x = float (V.get_uint16_be view (!pos + 12)) and y = float (V.get_uint16_be view (!pos + 14)) in
        let dpi = if units = 1 then 1. else if units = 2 then 2.54 else 0. in
        if dpi <> 0. && x <> 0. && y <> 0. then (result := Some (72. /. (x *. dpi), 72. /. (y *. dpi)); stop := true)
      end;
      if not !stop then (if marker = 0xda then stop := true (* start of scan *) else pos := !pos + 2 + len)
    done
  end;
  (* TODO: EXIF resolution, as jpeg_get_bbox does *)
  Option.value !result ~default:(1., 1.)

type t = {
  load_file : string -> bytes option Fut.t;
  files : opened option Fut.t Js.Strings.t;
  renders : drawable option Fut.t Js.Strings.t;  (* "file\npage\nscale" → drawable *)
}


let create load_file = { load_file; files = Js.Strings.create 16; renders = Js.Strings.create 16 }

let warn parts = Brr.Console.warn parts

let open_ t file : opened option Fut.t =
  match Js.Strings.find_opt t.files file with
  | Some f -> f
  | None ->
    let f = Fut.bind (t.load_file file) (function
        | None -> warn [Jstr.v ("renderer: missing image " ^ file)]; Fut.return None
        | Some bytes ->
          let fail err = warn [Jstr.v ("renderer: cannot load image " ^ file ^ ":"); err]; None in
          let b i = Js.byte bytes i in
          (* The contents decide: a PNG can be named .pdf (as in the engine) *)
          let raster = (b 0 = 0x89 && b 1 = 0x50) || (b 0 = 0xff && b 1 = 0xd8) || (b 0 = 0x42 && b 1 = 0x4d) in
          match Js_error.catch (fun () ->
              if not raster && (Js.test (Js.re ~flags:"i" {|\.pdf$|}) (Jstr.v file) || b 0 = 0x25) then
                (* (the bytes transferred to the pdf.js worker: a copy) *)
                Fut.map (function Ok pdf -> Some (Pdf_document pdf) | Error e -> fail e)
                  (Pdfjs.get_document (Brr.Tarray.slice bytes))
              else begin
                let dx, dy = raster_density bytes in
                Fut.map (function
                    | Ok bitmap ->
                      Some (Raster_image { source = bitmap; x = 0.; y = 0.;
                                           width = Canvas.image_width bitmap *. dx; height = Canvas.image_height bitmap *. dy })
                    | Error e -> fail e)
                  (Canvas.image_bitmap bytes)
              end) with
          | Ok f -> f
          | Error e -> Fut.return (fail e)) in
    Js.Strings.replace t.files file f;
    f

(* The file changed: load it again when needed. The document can name it
   with another case. *)
let forget t file =
  let lower = String.lowercase_ascii file in
  let same name = String.lowercase_ascii (Jstr.to_string (Js.replace (Js.re {|^(?:\.\/+)+|}) ~by:"" (Jstr.v name))) = lower in
  List.iter (fun name -> if same name then Js.Strings.remove t.files name)
    (Js.Strings.fold (fun k _ acc -> k :: acc) t.files []);
  List.iter (fun key ->
      let name = match String.index_opt key '\n' with Some i -> String.sub key 0 i | None -> key in
      if same name then Js.Strings.remove t.renders key)
    (Js.Strings.fold (fun k _ acc -> k :: acc) t.renders [])

let page_view = Pdfjs.view
let rotated page = Float.rem (Pdfjs.rotate page) 180. <> 0.

let get_page pdf number =
  let n = Pdfjs.num_pages pdf in
  Pdfjs.get_page pdf (Int.min (Int.max 1 number) n)

(* The rectangle covered by a picture in its image space (bp, y up): the
   crop box of a PDF page, rotated, or the natural size of a raster image.
   None if the picture cannot be loaded. *)
let box t file page_number =
  Fut.bind (open_ t file) (function
      | None -> Fut.return None
      | Some (Raster_image r) -> Fut.return (Some { kind = Raster; bx = r.x; by = r.y; bwidth = r.width; bheight = r.height })
      | Some (Pdf_document pdf) ->
        Fut.map (function
            | Ok page ->
              let v = page_view page and rot = rotated page in
              Some { kind = Pdf; bx = v.(0); by = v.(1);
                     bwidth = (if rot then v.(3) -. v.(1) else v.(2) -. v.(0));
                     bheight = (if rot then v.(2) -. v.(0) else v.(3) -. v.(1)) }
            | Error e ->
              warn [Jstr.v (Printf.sprintf "renderer: cannot load %s page %d:" file page_number); e];
              None)
          (match Js_error.catch (fun () -> get_page pdf page_number) with Ok f -> f | Error e -> Fut.return (Error e)))

let render_pdf_page pdf page_number scale : drawable Fut.or_error =
  let open Fut.Result_syntax in
  let* page = get_page pdf page_number in
  let viewport = Pdfjs.viewport page ~scale in
  let canvas = Canvas.create_canvas () in
  Canvas.set_width canvas (Float.ceil (Pdfjs.viewport_width viewport));
  Canvas.set_height canvas (Float.ceil (Pdfjs.viewport_height viewport));
  let+ () = Pdfjs.render page canvas viewport in
  (* Crop box in user space, rotated like the displayed page: like the
     /Rotate matrix of dvipdfmx, the lower-left corner stays in place. *)
  let v = page_view page and rot = rotated page in
  { source = Canvas.image_of_canvas canvas; x = v.(0); y = v.(1);
    width = (if rot then v.(3) -. v.(1) else v.(2) -. v.(0));
    height = (if rot then v.(2) -. v.(0) else v.(3) -. v.(1)) }

(* A drawable covering a rectangle of the image space; px_per_bp is the
   wanted resolution, in device pixels per bp of image space. *)
let get t file page_number px_per_bp =
  Fut.bind (open_ t file) (function
      | None -> Fut.return None
      | Some (Raster_image r) -> Fut.return (Some r)
      | Some (Pdf_document pdf) ->
        (* Render PDF pages at the next power of two of the needed resolution. *)
        let scale = Float.pow 2. (Float.min 4. (Float.max (-2.) (Float.ceil (Float.log2 px_per_bp)))) in
        let key = Printf.sprintf "%s\n%d\n%s" file page_number (Js.num_str scale) in
        match Js.Strings.find_opt t.renders key with
        | Some f -> f
        | None ->
          let f = Fut.map (function
              | Ok d -> Some d
              | Error e ->
                warn [Jstr.v (Printf.sprintf "renderer: cannot render %s page %d:" file page_number); e];
                None)
              (match Js_error.catch (fun () -> render_pdf_page pdf page_number scale) with
               | Ok f -> f
               | Error e -> Fut.return (Error e)) in
          Js.Strings.replace t.renders key f;
          f)
