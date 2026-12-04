(* (see pvec.mli) *)

module type LEAF = sig
  type t
  val size : int
  val create : unit -> t
  val copy : t -> t
  val summary : t -> int -> int
end

module type S = sig
  type leaf

  type t
  (** The vector, going on *)

  type snap
  (** A snapshot *)

  val create : unit -> t
  val length : t -> int

  val snapshot : t -> snap
  val snap_length : snap -> int

  val empty : snap

  val slot : t -> leaf * int
  (** The leaf and the index in it of a record added at the end (written
      by the caller, before the next operation) *)

  val truncate : t -> int -> unit
  (** [truncate t n]: the first n records only *)

  val find : snap -> int -> leaf * int
  (** The leaf of record i (< length) and its index in it: to read only *)

  val find_live : t -> int -> leaf * int

  val set : snap -> int -> (leaf -> int -> unit) -> snap
  (** [set s i write]: another snapshot, the record i (< length) written by
      write on a copy of its leaf (O(log n) and a leaf) *)

  val summary : snap -> int
  (** The min of the summaries of its leaves *)
end

let bits = 5
let width = 1 lsl bits

module Make (L : LEAF) = struct
  type leaf = L.t
  (* A node: a leaf (full), or its children, with the summary of all *)
  type node = Leaf of L.t * int | Node of node array * int

  let node_summary = function Leaf (_, s) | Node (_, s) -> s
  let children_summary cs = Array.fold_left (fun m c -> Int.min m (node_summary c)) max_int cs

  (* The tree: [leaves] full leaves under [root], [depth] levels of nodes
     above them (0: the root is the leaf; the root of an empty tree is
     None). Leaf l is found by its digits in base width, from the top *)
  type tree = { root : node option; depth : int; leaves : int }

  let empty_tree = { root = None; depth = 0; leaves = 0 }

  let rec capacity d = if d = 0 then 1 else width * capacity (d - 1)

  let rec leaf_at node d l =
    match node with
    | Leaf (x, _) -> x
    | Node (cs, _) ->
      let below = capacity (d - 1) in
      leaf_at cs.(l / below) (d - 1) (l mod below)

  (* A path down to a single leaf, d levels *)
  let rec path d leaf = if d = 0 then leaf else let c = path (d - 1) leaf in Node ([| c |], node_summary c)

  (* The leaf added after the l leaves of node (l < capacity d) *)
  let rec insert node d l leaf =
    match node with
    | Leaf _ -> assert false
    | Node (cs, _) ->
      let below = capacity (d - 1) in
      let i = l / below in
      let cs =
        if i < Array.length cs then begin
          let cs = Array.copy cs in
          cs.(i) <- insert_or_path cs.(i) (d - 1) (l mod below) leaf;
          cs
        end
        else Array.append cs [| path (d - 1) leaf |] in
      Node (cs, children_summary cs)
  and insert_or_path node d l leaf = if d = 0 then leaf else insert node d l leaf

  let push tree leaf =
    let node = Leaf (leaf, L.summary leaf L.size) in
    match tree.root with
    | None -> { root = Some node; depth = 0; leaves = 1 }
    | Some root ->
      if tree.leaves = capacity tree.depth then
        let top = Node ([| root; path tree.depth node |], Int.min (node_summary root) (node_summary node)) in
        { root = Some top; depth = tree.depth + 1; leaves = tree.leaves + 1 }
      else { tree with root = Some (insert root tree.depth tree.leaves node); leaves = tree.leaves + 1 }

  (* Without its last leaf (l: the index of that leaf), None if empty *)
  let rec remove node d l =
    match node with
    | Leaf _ -> None
    | Node (cs, _) ->
      let below = capacity (d - 1) in
      let i = l / below in
      let cs = match remove cs.(i) (d - 1) (l mod below) with
        | None -> Array.sub cs 0 i
        | Some c -> let cs = Array.copy cs in cs.(i) <- c; cs in
      if Array.length cs = 0 then None else Some (Node (cs, children_summary cs))

  (* Its last leaf, and the tree without it *)
  let pop tree =
    match tree.root with
    | None -> assert false
    | Some root ->
      let last = leaf_at root tree.depth (tree.leaves - 1) in
      let leaves = tree.leaves - 1 in
      let rec shrink node d =
        match node with
        | Node ([| c |], _) when d > 0 && leaves <= capacity (d - 1) -> shrink c (d - 1)
        | _ -> node, d in
      let tree = match remove root tree.depth (tree.leaves - 1) with
        | None -> empty_tree
        | Some root -> let root, depth = shrink root tree.depth in { root = Some root; depth; leaves } in
      last, tree

  type t = {
    mutable tree : tree;
    mutable tail : L.t;
    mutable n_tail : int;
    mutable shared : int; (* the records of the tail that a snapshot has *)
  }

  type snap = { s_tree : tree; s_tail : L.t; s_n : int }

  let create () = { tree = empty_tree; tail = L.create (); n_tail = 0; shared = 0 }
  let length t = t.tree.leaves * L.size + t.n_tail

  let snapshot t =
    t.shared <- Int.max t.shared t.n_tail;
    { s_tree = t.tree; s_tail = t.tail; s_n = length t }

  let snap_length s = s.s_n
  let empty = { s_tree = empty_tree; s_tail = L.create (); s_n = 0 }

  let slot t =
    if t.n_tail = L.size then begin
      t.tree <- push t.tree t.tail;
      t.tail <- L.create ();
      t.n_tail <- 0;
      t.shared <- 0
    end
    else if t.n_tail < t.shared then begin
      t.tail <- L.copy t.tail;
      t.shared <- 0
    end;
    let j = t.n_tail in
    t.n_tail <- j + 1;
    t.tail, j

  let truncate t n =
    if n < length t then begin
      let in_tree = t.tree.leaves * L.size in
      if n >= in_tree then t.n_tail <- n - in_tree
      else begin
        (* (the leaf of n becomes the tail: a copy, snapshots may have it) *)
        let keep = n / L.size in
        let last = ref t.tail in
        while t.tree.leaves > keep do
          let leaf, tree = pop t.tree in
          last := leaf;
          t.tree <- tree
        done;
        t.tail <- L.copy !last;
        t.n_tail <- n - keep * L.size;
        t.shared <- 0
      end
    end

  let find_in tree tail i =
    let in_tree = tree.leaves * L.size in
    if i >= in_tree then tail, i - in_tree
    else match tree.root with
      | Some root -> leaf_at root tree.depth (i / L.size), i mod L.size
      | None -> assert false

  let find s i = find_in s.s_tree s.s_tail i
  let find_live t i = find_in t.tree t.tail i

  (* The tree with leaf l replaced *)
  let rec replace node d l leaf =
    match node with
    | Leaf _ -> leaf
    | Node (cs, _) ->
      let below = capacity (d - 1) in
      let cs = Array.copy cs in
      cs.(l / below) <- replace cs.(l / below) (d - 1) (l mod below) leaf;
      Node (cs, children_summary cs)

  let set s i write =
    let in_tree = s.s_tree.leaves * L.size in
    if i >= in_tree then begin
      let tail = L.copy s.s_tail in
      write tail (i - in_tree);
      { s with s_tail = tail }
    end
    else match s.s_tree.root with
      | None -> assert false
      | Some root ->
        let leaf = L.copy (leaf_at root s.s_tree.depth (i / L.size)) in
        write leaf (i mod L.size);
        let node = Leaf (leaf, L.summary leaf L.size) in
        { s with s_tree = { s.s_tree with root = Some (replace root s.s_tree.depth (i / L.size) node) } }

  let summary s =
    let tree = match s.s_tree.root with Some r -> node_summary r | None -> max_int in
    Int.min tree (L.summary s.s_tail (s.s_n - s.s_tree.leaves * L.size))
end
