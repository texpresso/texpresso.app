(* (see highlight_js.mli) *)

type t = Jv.t

let get () = Jv.get Jv.global "hljs"
let has_language h name = Js.truthy (Jv.call h "getLanguage" [| Jv.of_jstr name |])

type node = Text of Jstr.t | Scope of { scope : string option; children : node list }

let string = Jstr.v "string"
let rec node n =
  if Js.Str.equal (Jv.typeof n) string then Text (Jv.to_jstr n)
  else
    let scope = Jv.get n "scope" in
    Scope { scope = (if Js.truthy scope then Some (Jv.to_string scope) else None);
            children = Jv.to_list node (Jv.get n "children") }

let highlight h code ~language =
  let result = Jv.call h "highlight"
      [| Jv.of_jstr code; Jv.obj [| "language", Jv.of_jstr language; "ignoreIllegals", Jv.true' |] |] in
  node (Jv.get (Jv.get result "_emitter") "rootNode")
