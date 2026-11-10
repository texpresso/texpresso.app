(* Archives: zip (made and read, compressed with the browser's deflate), and
   read only: tar, gzipped or not, and a single gzipped file (arXiv's
   sources: a .tar.gz, or a .gz of the one .tex file, saved with these
   names or none).

     Zip.make_zip [path, bytes; ...] ~date   (* → a Blob *)
     Zip.read_zip bytes                      (* → [path, bytes; ...] of the files *)
     Zip.archive_kind name bytes             (* `Zip, `Tar, `Gzip or None *)
     Zip.read_archive name bytes             (* → [path, bytes; ...] *)
     Zip.archive_base name                   (* "paper" for paper.tar.gz *)

   The asynchronous ones are futures of results, the error that of
   JavaScript (Jv.Error.t).

   (A port of ui/zip.js.) *)

open Brr

type bytes = Tarray.uint8
type entries = (Jstr.t * bytes) list

let get = Js.byte
let length = Tarray.length
let fail msg = Error (Jv.Error.v (Jstr.v msg))

let crc_table = lazy (Array.init 256 (fun n ->
    let c = ref (Int32.of_int n) in
    for _ = 0 to 7 do
      c := if Int32.logand !c 1l <> 0l then Int32.logxor 0xedb88320l (Int32.shift_right_logical !c 1)
        else Int32.shift_right_logical !c 1
    done;
    !c))

let crc32 bytes =
  let table = Lazy.force crc_table in
  let c = ref 0xffffffffl in
  for i = 0 to length bytes - 1 do
    c := Int32.logxor table.(Int32.to_int (Int32.logand (Int32.logxor !c (Int32.of_int (get bytes i))) 0xffl))
        (Int32.shift_right_logical !c 8)
  done;
  Int32.logxor !c 0xffffffffl

(* new Uint8Array(await new Response(stream).arrayBuffer()) *)
let read_stream stream : bytes Fut.or_error =
  let response = Jv.new' (Jv.get Jv.global "Response") [| stream |] in
  Fut.of_promise ~ok:(fun b -> Tarray.of_buffer Tarray.Uint8 (Tarray.Buffer.of_jv b))
    (Jv.call response "arrayBuffer" [||])

let blob_stream (bytes : bytes) =
  Jv.call (Jv.new' (Jv.get Jv.global "Blob") [| Jv.of_array Tarray.to_jv [| bytes |] |]) "stream" [||]

(* stream.pipeThrough(new (CompressionStream|DecompressionStream)(format)) *)
let pipe stream cls format =
  Jv.call stream "pipeThrough" [| Jv.new' (Jv.get Jv.global cls) [| Jv.of_string format |] |]

let deflate bytes : bytes option Fut.or_error =
  if Jv.is_undefined (Jv.get Jv.global "CompressionStream") then Fut.return (Ok None)
  else Fut.map (Result.map Option.some) (read_stream (pipe (blob_stream bytes) "CompressionStream" "deflate-raw"))

(* MS-DOS date and time *)
let dos_time (date : Jv.t) =
  let f m = Jv.to_int (Jv.call date m [||]) in
  (f "getHours" lsl 11 lor f "getMinutes" lsl 5 lor f "getSeconds" asr 1,
   (f "getFullYear" - 1980) lsl 9 lor (f "getMonth" + 1) lsl 5 lor f "getDate")

let make_zip ?date (entries : entries) : Blob.t Fut.or_error =
  let date = match date with Some d -> d | None -> Jv.new' (Jv.get Jv.global "Date") [||] in
  let time, day = dos_time date in
  let open Fut.Result_syntax in
  let rec loop entries parts central offset =
    match entries with
    | [] -> Fut.return (Ok (List.rev parts, List.rev central, offset))
    | (path, data) :: rest ->
      let name = Js.encode path in
      let crc = crc32 data in
      let* deflated = deflate data in
      let compress, body = match deflated with
        | Some d when length d < length data -> true, d
        | _ -> false, data in
      (* Fields shared by the local and the central headers, from "version
         needed": UTF-8 names (flag 11), method, time, crc, sizes, name length *)
      let common = Tarray.Data_view.of_buffer (Tarray.Buffer.create 26) in
      Tarray.Data_view.set_uint16_le common 0 20;
      Tarray.Data_view.set_uint16_le common 2 (1 lsl 11);
      Tarray.Data_view.set_uint16_le common 4 (if compress then 8 else 0);
      Tarray.Data_view.set_uint16_le common 6 time;
      Tarray.Data_view.set_uint16_le common 8 day;
      Tarray.Data_view.set_uint32_le common 10 crc;
      Tarray.Data_view.set_uint32_le common 14 (Int32.of_int (length body));
      Tarray.Data_view.set_uint32_le common 18 (Int32.of_int (length data));
      Tarray.Data_view.set_uint16_le common 22 (length name);
      let common = Tarray.of_buffer Tarray.Uint8 (Tarray.Data_view.buffer common) in

      let local = Tarray.create Tarray.Uint8 30 in
      Tarray.Data_view.set_uint32_le (Tarray.Data_view.of_buffer (Tarray.buffer local)) 0 0x04034b50l;
      Tarray.set_tarray local ~dst:4 common;

      let header = Tarray.create Tarray.Uint8 46 in
      let view = Tarray.Data_view.of_buffer (Tarray.buffer header) in
      Tarray.Data_view.set_uint32_le view 0 0x02014b50l;
      Tarray.Data_view.set_uint16_le view 4 20; (* version made by *)
      Tarray.set_tarray header ~dst:6 common;
      Tarray.Data_view.set_uint32_le view 42 (Int32.of_int offset);
      loop rest (body :: name :: local :: parts) (name :: header :: central)
        (offset + length local + length name + length body)
  in
  let+ parts, central, offset = loop entries [] [] 0 in
  let size = List.fold_left (fun n part -> n + length part) 0 central in
  let end_ = Tarray.create Tarray.Uint8 22 in
  let view = Tarray.Data_view.of_buffer (Tarray.buffer end_) in
  let n = List.length entries in
  Tarray.Data_view.set_uint32_le view 0 0x06054b50l;
  Tarray.Data_view.set_uint16_le view 8 n;
  Tarray.Data_view.set_uint16_le view 10 n;
  Tarray.Data_view.set_uint32_le view 12 (Int32.of_int size);
  Tarray.Data_view.set_uint32_le view 16 (Int32.of_int offset);
  Blob.of_jv (Jv.new' (Jv.get Jv.global "Blob")
                [| Jv.of_list Tarray.to_jv (parts @ central @ [end_]);
                   Jv.obj [| "type", Jv.of_string "application/zip" |] |])

let decompress format bytes = read_stream (pipe (blob_stream bytes) "DecompressionStream" format)
let inflate = decompress "deflate-raw"

(* Zstandard (method 93, as written by recent 7-Zip forks, Python 3.14...):
   the browser's when it has it, or fzstd (vendor/, loaded when first
   needed) *)
let fzstd = ref None
let unzstd bytes : bytes Fut.or_error =
  match Jv.new' (Jv.get Jv.global "DecompressionStream") [| Jv.of_string "zstd" |] with
  | _ -> decompress "zstd" bytes
  | exception Jv.Error _ ->
    let m = match !fzstd with
      | Some m -> m
      | None ->
        let m = Fut.of_promise ~ok:Fun.id (Js.import "vendor/fzstd.mjs") in
        fzstd := Some m;
        Fut.await m (function Error _ -> fzstd := None | Ok _ -> ());
        m in
    Fut.map (Result.map (fun m -> Tarray.of_jv (Jv.call m "decompress" [| Tarray.to_jv bytes |]))) m

let is_zip bytes = length bytes >= 4 && get bytes 0 = 0x50 && get bytes 1 = 0x4b
                   && (get bytes 2 = 3 || get bytes 2 = 5)

(* The files of an archive (stored, deflated or Zstandard; not encrypted,
   not zip64) *)
let read_zip (bytes : bytes) : entries Fut.or_error =
  let view = Tarray.Data_view.of_buffer ~byte_offset:(Tarray.byte_offset bytes)
      ~byte_length:(Tarray.byte_length bytes) (Tarray.buffer bytes) in
  let u16 i = Tarray.Data_view.get_uint16_le view i in
  let u32 i = Tarray.Data_view.get_uint32_le view i in
  (* End of central directory: 22 bytes, then a comment of up to 64 KiB *)
  let n = length bytes in
  let end_ = ref (-1) and i = ref (n - 22) in
  while !end_ < 0 && !i >= max 0 (n - 22 - 0xffff) do
    if u32 !i = 0x06054b50l then end_ := !i;
    decr i
  done;
  if !end_ < 0 then Fut.return (fail "not a zip archive")
  else begin
    let count = u16 (!end_ + 10) in
    (* (ints are 32 bits: offsets and sizes from 2 GiB on are not read) *)
    let large x = Int32.compare x 0l < 0 in
    let rec loop k at acc =
      if k = count then Fut.return (Ok (List.rev acc))
      else if u32 at <> 0x02014b50l then Fut.return (fail "invalid zip archive")
      else begin
        let flags = u16 (at + 8) and meth = u16 (at + 10) in
        let size = u32 (at + 20) in
        let name_length = u16 (at + 28) in
        let skip = name_length + u16 (at + 30) + u16 (at + 32) in
        let offset = u32 (at + 42) in
        let name = Js.decode (Tarray.sub ~start:(at + 46) ~stop:(at + 46 + name_length) bytes) in
        let at = at + 46 + skip in
        let msg s = Fut.return (fail (Jstr.to_string name ^ s)) in
        if Jstr.ends_with ~suffix:(Jstr.v "/") name then loop (k + 1) at acc (* a directory *)
        else if flags land 1 <> 0 then msg ": encrypted"
        else if size = 0xffffffffl || offset = 0xffffffffl then msg ": zip64 is not supported"
        else if large size || large offset then msg ": 2 GiB or more is not supported"
        else begin
          let size = Int32.to_int size and offset = Int32.to_int offset in
          let start = offset + 30 + u16 (offset + 26) + u16 (offset + 28) in
          let data = Tarray.sub ~start ~stop:(start + size) bytes in
          let next f = Fut.bind f (function Ok d -> loop (k + 1) at ((name, d) :: acc) | Error e -> Fut.return (Error e)) in
          if meth = 0 then next (Fut.return (Ok (Tarray.slice data)))
          else if meth = 8 then next (inflate data)
          else if meth = 93 then next (unzstd data)
          else msg (Printf.sprintf ": unsupported compression method %d" meth)
        end
      end in
    let at = u32 (!end_ + 16) in
    if large at then Fut.return (fail "2 GiB or more is not supported") else loop 0 (Int32.to_int at) []
  end

(* ----------------------------------------------------------------- *)
(* tar and gzip *)

let is_gzip bytes = length bytes >= 18 && get bytes 0 = 0x1f && get bytes 1 = 0x8b && get bytes 2 = 8

(* A NUL-terminated string of a field *)
let text bytes at len =
  let end_ = ref at in
  while !end_ < at + len && Js.truthy (Jv.of_int (get bytes !end_)) do incr end_ done;
  Js.decode (Tarray.sub ~start:at ~stop:!end_ bytes)

(* parseInt(s, radix) *)
let parse_int s radix = Jv.to_float (Jv.apply (Jv.get Jv.global "parseInt") [| Jv.of_jstr s; Jv.of_int radix |])

(* A tar header at offset at: its checksum (the sum of its bytes, the field
   counted as spaces) is right *)
let is_tar_header ?(at = 0) bytes =
  if length bytes < at + 512 then false
  else begin
    let field = Jstr.trim (text bytes (at + 148) 8) in
    if not (Js.test (Js.re "^[0-7]+$") field) then false
    else begin
      let sum = ref 0 in
      for i = 0 to 511 do sum := !sum + (if i >= 148 && i < 156 then 32 else get bytes (at + i)) done;
      float !sum = parse_int field 8
    end
  end

(* A number of a field: octal, or base 256 (high bit set) for large ones *)
let number bytes at len =
  if get bytes at land 0x80 <> 0 then begin
    let value = ref (float (get bytes at land 0x7f)) in
    for i = at + 1 to at + len - 1 do value := !value *. 256. +. float (get bytes i) done;
    !value
  end else
    let t = Jstr.trim (text bytes at len) in
    parse_int (if Jstr.is_empty t then Jstr.v "0" else t) 8

(* "LENGTH key=value\n" records *)
let pax_records data =
  let out = Hashtbl.create 4 in
  let at = ref 0 and stop = ref false in
  let n = length data in
  while not !stop && !at < n do
    let space = Jv.to_int (Jv.call (Tarray.to_jv data) "indexOf" [| Jv.of_int 0x20; Jv.of_int !at |]) in
    let len = parse_int (Js.decode (Tarray.sub ~start:!at ~stop:(if space < 0 then n + space else space) data)) 10 in
    if space < 0 || not (len > 0.) then stop := true
    else begin
      let len = int_of_float len in
      let record = Js.decode (Tarray.sub ~start:(space + 1) ~stop:(!at + len - 1) data) in
      (match Jstr.find_sub ~sub:(Jstr.v "=") record with
       | Some eq when eq > 0 ->
         Hashtbl.replace out (Jstr.to_string (Jstr.slice ~stop:eq record)) (Jstr.slice ~start:(eq + 1) record)
       | _ -> ());
      at := !at + len
    end
  done;
  out

(* The files of a tar archive (regular files; links and devices left out).
   Long names: ustar's prefix, pax headers (path), GNU's ././@LongLink. *)
let read_tar bytes : (entries, Jv.Error.t) result =
  let n = length bytes in
  let rec loop at long_name pax acc =
    if at + 512 > n then Ok (List.rev acc)
    else if (let zero = ref true in
             for i = at to at + 511 do if get bytes i <> 0 then zero := false done; !zero)
    then Ok (List.rev acc) (* the end *)
    else if not (is_tar_header ~at bytes) then fail "invalid tar archive"
    else begin
      let size = number bytes (at + 124) 12 in
      let type_ = let t = get bytes (at + 156) in Char.chr (if t = 0 then 0x30 else t) in
      let name = text bytes at 100 in
      let name =
        if Jstr.equal (text bytes (at + 257) 5) (Jstr.v "ustar") then
          let prefix = text bytes (at + 345) 155 in
          if Jstr.is_empty prefix then name else Jstr.concat ~sep:(Jstr.v "/") [prefix; name]
        else name in
      let size = int_of_float size in
      let data = Tarray.sub ~start:(min n (at + 512)) ~stop:(min n (at + 512 + size)) bytes in
      if length data < size then fail "truncated tar archive"
      else begin
        let at = at + 512 + (size + 511) / 512 * 512 in
        match type_ with
        | 'L' -> loop at (Some (text data 0 (length data))) pax acc
        | 'x' -> loop at long_name (pax_records data) acc
        | 'g' -> loop at long_name pax acc
        | _ ->
          let name = match Hashtbl.find_opt pax "path", long_name with
            | Some p, _ -> p | None, Some l -> l | None, None -> name in
          let acc =
            if (type_ = '0' || type_ = '7') && not (Jstr.ends_with ~suffix:(Jstr.v "/") name)
            then (Js.replace (Js.re {|^(?:\.\/+)+|}) ~by:"" name, Tarray.slice data) :: acc
            else acc in
          loop at None (Hashtbl.create 1) acc
      end
    end in
  loop 0 None (Hashtbl.create 1) []

let gunzip = decompress "gzip"

(* The name a gzip member was made from (FNAME), if it says *)
let gzip_name bytes =
  if get bytes 3 land 8 = 0 then None
  else begin
    let at = if get bytes 3 land 4 <> 0 then 10 + 2 + (get bytes 10 lor (get bytes 11 lsl 8)) else 10 in (* FEXTRA *)
    let end_ = Jv.to_int (Jv.call (Tarray.to_jv bytes) "indexOf" [| Jv.of_int 0; Jv.of_int at |]) in
    if end_ < 0 then None
    else begin
      (* (latin-1, by the format) *)
      let codes = Jv.to_array Fun.id (Jv.call (Jv.get Jv.global "Array") "from"
                                        [| Tarray.to_jv (Tarray.sub ~start:at ~stop:(min end_ (at + 255)) bytes) |]) in
      let name = Jv.to_jstr (Jv.apply (Jv.get (Jv.get Jv.global "String") "fromCharCode") codes) in
      let last = Array.to_list (Brr.Regexp.split (Js.re {|[\\/]|}) name) |> List.rev |> List.hd in
      if Jstr.is_empty last then None else Some last
    end
  end

let archive_ext = Js.re ~flags:"i" {|\.(?:zip|tar\.gz|tgz|tar|gz)$|}
let archive_base name =
  let base = Js.replace archive_ext ~by:"" name in
  if Jstr.is_empty base then name else base

let last_segment name = List.hd (List.rev (Jstr.cuts ~sep:(Jstr.v "/") name))

type kind = Zip | Tar | Gzip

(* What archive bytes named name are. A zip only with its extension (a
   .docx is a zip too); tar and gzip with theirs, or with no extension
   (arXiv's downloads, saved as 2401.12345) *)
let archive_kind name bytes =
  let base = last_segment name in
  let ext = match Js.exec (Js.re {|\.([^.]*)$|}) base with
    | Some m -> Jstr.lowercased (Option.get (Js.group m 1)) | None -> Jstr.empty in
  let is s = Jstr.equal ext (Jstr.v s) in
  let bare = Jstr.is_empty ext || Js.test (Js.re {|^\d+v?\d*$|}) ext in (* none (2401.12345v2: not an extension) *)
  if is "zip" then (if is_zip bytes then Some Zip else None)
  else if (bare || is "gz" || is "tgz") && is_gzip bytes then Some Gzip
  else if (bare || is "tar") && is_tar_header bytes then Some Tar
  else None

(* The files of an archive (see archive_kind). A gzipped tar gives its
   files; a single gzipped file, itself: named as it was, or as the archive
   (a .tex if it looks like TeX) *)
let read_archive name bytes : entries Fut.or_error =
  match archive_kind name bytes with
  | Some Zip -> read_zip bytes
  | Some Tar -> Fut.return (read_tar bytes)
  | None -> Fut.return (fail "not an archive")
  | Some Gzip ->
    Fut.bind (gunzip bytes) (function
        | Error e -> Fut.return (Error e)
        | Ok data ->
          if is_tar_header data then Fut.return (read_tar data)
          else begin
            let inner = match gzip_name bytes with Some n -> n | None -> archive_base (last_segment name) in
            let inner =
              if not (Js.test (Js.re ~flags:"i" {|\.[a-z]\w*$|}) inner)
              && Js.test (Js.re {|^\s*[\\%]|}) (Js.decode (Tarray.sub ~start:0 ~stop:(min 200 (length data)) data))
              then Jstr.append inner (Jstr.v ".tex") else inner in
            Fut.return (Ok [inner, data])
          end)

let exports =
  let entries_js = Jv.of_list (fun (name, data) -> Jv.of_array Fun.id [| Jv.of_jstr name; Tarray.to_jv data |]) in
  (* (an exception of JavaScript rejects the promise, as in an async function) *)
  let promise f fut = Fut.to_promise ~ok:f (try fut () with Jv.Error e -> Fut.return (Error e)) in
  let or_throw = function Ok v -> v | Error e -> Jv.throw (Jv.Error.message e) in
  Jv.obj [|
    "makeZip", Jv.callback ~arity:2 (fun entries date ->
        let entries = Jv.to_list (fun e ->
            (Jv.to_jstr (Jv.Jarray.get e 0), Tarray.of_jv (Jv.Jarray.get e 1))) entries in
        let date = if Jv.is_undefined date then None else Some date in
        promise Blob.to_jv (fun () -> make_zip ?date entries));
    "readZip", Jv.callback ~arity:1 (fun bytes -> promise entries_js (fun () -> read_zip (Tarray.of_jv bytes)));
    "isZip", Jv.callback ~arity:1 (fun bytes -> Jv.of_bool (is_zip (Tarray.of_jv bytes)));
    "readTar", Jv.callback ~arity:1 (fun bytes -> entries_js (or_throw (read_tar (Tarray.of_jv bytes))));
    "archiveBase", Jv.callback ~arity:1 (fun name -> Jv.of_jstr (archive_base (Jv.to_jstr name)));
    "archiveKind", Jv.callback ~arity:2 (fun name bytes ->
        match archive_kind (Jv.to_jstr name) (Tarray.of_jv bytes) with
        | Some Zip -> Jv.of_string "zip" | Some Tar -> Jv.of_string "tar"
        | Some Gzip -> Jv.of_string "gzip" | None -> Jv.null);
    "readArchive", Jv.callback ~arity:2 (fun name bytes ->
        promise entries_js (fun () -> read_archive (Jv.to_jstr name) (Tarray.of_jv bytes)));
  |]
