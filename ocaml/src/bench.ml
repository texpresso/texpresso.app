(* The page with the hot paths exposed to the benchmarks
   (globalThis.texpresso_bench), timed from JavaScript with the same inputs
   as those of the former JavaScript modules. Not part of the app: built
   with `dune build ./src/bench.bc.js` and served in place of ocaml.js. *)
let promise f = Fut.to_promise ~ok:Fun.id (Fut.map (fun x -> Ok x) f)
let bytes = Brr.Tarray.of_jv
let str = Jv.to_jstr

let () =
  Page.register ();
  Jv.set Jv.global "texpresso_bench" (Jv.obj [|
      (* The renderer: a viewer whose files come from load(name) (a promise
         of bytes or null) *)
      "viewer", Jv.callback ~arity:1 (fun load ->
          Jv.repr (Render.create (fun name ->
              Fut.map (function Ok b when Js.truthy b -> Some (bytes b) | _ -> None)
                (Js.await_js (Jv.apply load [| Jv.of_string name |])))));
      "update", Jv.callback ~arity:2 (fun v b -> Render.update (Obj.magic v) (bytes b); Jv.undefined);
      "pageCount", Jv.callback ~arity:1 (fun v -> Jv.of_int (Render.page_count (Obj.magic v)));
      "layout", Jv.callback ~arity:2 (fun v i -> promise (Fut.map (fun _ -> Jv.undefined) (Render.layout (Obj.magic v) (Jv.to_int i))));
      "renderPage", Jv.callback ~arity:4 (fun v i canvas scale ->
          promise (Fut.map (fun _ -> Jv.undefined)
                     (Render.render_page ~zoom:(Render.Zoom (Jv.to_float scale)) (Obj.magic v) (Jv.to_int i) canvas)));
      (* The tags of the app's run: the glyphs of the pages, the source at
         points, the caret of lines *)
      "glyphPages", Jv.callback ~arity:1 (fun _ ->
          let n = Render.page_count (App.viewer ()) in
          promise (Fut.map (fun pages -> Jv.repr (Array.of_list pages))
                     (Fut.of_list (List.init n (fun index ->
                          Fut.map (fun glyphs -> { Tags.index; glyphs }) (App_index.page_glyphs index))))));
      "glyphPageCount", Jv.callback ~arity:1 (fun pages ->
          let pages : Tags.page array = Obj.magic pages in
          Jv.of_int (Array.fold_left (fun n (p : Tags.page) -> if Array.length p.glyphs > 0 then n + 1 else n) 0 pages));
      "sourceAt", Jv.callback ~arity:4 (fun pages k x y ->
          let pages : Tags.page array = Obj.magic pages in
          let t = Option.get (App_index.tag_index ()) in
          let p = pages.(Jv.to_int k mod Array.length pages) in
          ignore (Tags.source_at t p.glyphs (Jv.to_float x) (Jv.to_float y) App_index.text_of); Jv.undefined);
      "caret", Jv.callback ~arity:5 (fun pages n file line column ->
          let pages : Tags.page array = Obj.magic pages in
          let t = Option.get (App_index.tag_index ()) in
          let pages = Array.to_list (if Js.truthy n then Array.sub pages 0 (min (Jv.to_int n) (Array.length pages)) else pages) in
          ignore (Tags.caret t pages (str file) (Jv.to_int line) (Jv.to_int column) App_index.text_of); Jv.undefined);
      "parseLog", Jv.callback ~arity:1 (fun log -> ignore (Diagnostics.parse_log (str log)); Jv.undefined);
      "sha256", Jv.callback ~arity:1 (fun b -> Jv.of_string (Sha256.sha256 (bytes b)));
      "makeZip", Jv.callback ~arity:1 (fun entries ->
          promise (Fut.map (function Ok blob -> Brr.Blob.to_jv blob | Error e -> Jv.throw ~name:(Jstr.v "Error") (Jv.Error.message e))
                     (Zip.make_zip (Jv.to_list (fun e -> str (Jv.Jarray.get e 0), bytes (Jv.Jarray.get e 1)) entries))));
      "readZip", Jv.callback ~arity:1 (fun b -> promise (Fut.map (fun _ -> Jv.undefined) (Zip.read_zip (bytes b))));
      "hunspell", Jv.callback ~arity:2 (fun aff dic -> Jv.repr (Hunspell.create (str aff) (str dic)));
      "check", Jv.callback ~arity:2 (fun h w -> Jv.of_bool (Hunspell.check (Obj.magic h) (str w)));
      (* (words checked from OCaml, as the spell worker does) *)
      "checkAll", Jv.callback ~arity:3 (fun h words rounds ->
          let h = Obj.magic h and words = Array.map str (Jv.to_jv_array words) and ok = ref 0 in
          for _ = 1 to Jv.to_int rounds do Array.iter (fun w -> if Hunspell.check h w then incr ok) words done;
          Jv.of_int !ok);
      "suggest", Jv.callback ~arity:2 (fun h w -> ignore (Hunspell.suggest (Obj.magic h) (str w)); Jv.undefined);
      (* A file of the project, else of the bundle (as the preview has them) *)
      "load", Jv.callback ~arity:1 (fun name ->
          promise (Fut.map (Js.nullable Brr.Tarray.to_jv) (App_preview.load (Jv.to_string name))));
    |])
