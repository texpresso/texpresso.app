type text = { code : int -> int; length : int }

let code t i = if i >= 0 && i < t.length then t.code i else -1

let group_end ?(comments = true) t i ~open_ ~close =
  let open_ = Char.code open_ and close = Char.code close in
  let rec go j depth =
    if j >= t.length then None
    else
      let ch = t.code j in
      if ch = Char.code '\\' then go (j + 2) depth
      else if comments && ch = Char.code '%' then line_end (j + 1) depth
      else if ch = open_ then go (j + 1) (depth + 1)
      else if ch = close then (if depth = 1 then Some (j + 1) else go (j + 1) (depth - 1))
      else go (j + 1) depth
  and line_end j depth =
    if j >= t.length then None
    else if t.code j = Char.code '\n' then go (j + 1) depth
    else line_end (j + 1) depth in
  if code t i = open_ then go i 0 else None

let is_space ch = ch = Char.code ' ' || ch = Char.code '\t' || ch = Char.code '\n' || ch = Char.code '\r'

let spaces t i =
  let i = ref i in
  while !i < t.length && is_space (t.code !i) do incr i done;
  !i

let rec options_end ?comments t i =
  let j = spaces t i in
  match
    (match group_end ?comments t j ~open_:'[' ~close:']' with
     | None -> group_end ?comments t j ~open_:'<' ~close:'>'
     | e -> e)
  with
  | Some e -> options_end ?comments t e
  | None -> i
