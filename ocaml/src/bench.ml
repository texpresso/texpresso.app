let () =
  Page.register ();
  Bench_api.register {
    (* The renderer: a viewer whose files come from load(name) *)
    viewer = Render.create;
    update = (fun v b -> Render.update v b);
    page_count = Render.page_count;
    layout = (fun v i -> Fut.map ignore (Render.layout v i));
    render_page = (fun v i canvas scale ->
        Fut.map ignore (Render.render_page ~zoom:(Render.Zoom scale) v i canvas));
    (* The tags of the app's run: the glyphs of the pages, the source at
       points, the caret of lines *)
    glyph_pages = (fun () ->
        let n = Render.page_count (App.viewer ()) in
        Fut.map Array.of_list
          (Fut.of_list (List.init n (fun index ->
               Fut.map (fun glyphs -> { Tags.index; glyphs }) (App_index.page_glyphs index)))));
    glyph_page_count = (fun pages ->
        Array.fold_left (fun n (p : Tags.page) -> if Array.length p.glyphs > 0 then n + 1 else n) 0 pages);
    source_at = (fun pages k x y ->
        let t = Option.get (App_index.tag_index ()) in
        let p = pages.(k mod Array.length pages) in
        ignore (Tags.source_at t p.glyphs x y App_index.text_of));
    caret = (fun pages n file line column ->
        let t = Option.get (App_index.tag_index ()) in
        let pages = Array.to_list (match n with Some n -> Array.sub pages 0 (Int.min n (Array.length pages)) | None -> pages) in
        ignore (Tags.caret t pages file line column App_index.text_of));
    parse_log = (fun log -> ignore (Diagnostics.parse_log log));
    make_zip = Zip.make_zip;
    read_zip = (fun b -> Fut.map ignore (Zip.read_zip b));
    hunspell = Hunspell.create;
    check = Hunspell.check;
    (* (words checked from OCaml, as the spell worker does) *)
    check_all = (fun h words rounds ->
        let ok = ref 0 in
        for _ = 1 to rounds do Array.iter (fun w -> if Hunspell.check h w then incr ok) words done;
        !ok);
    suggest = (fun h w -> ignore (Hunspell.suggest h w));
    (* A file of the project, else of the bundle (as the preview has them) *)
    load = App_preview.load;
  }
