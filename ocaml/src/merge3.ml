type side = { changed : bool; present : bool }

type action = Nothing | Record | Take_there | Take_here | Conflict

let decide ~first ~prefer_here ~here ~there ~same =
  if not here.changed && not there.changed then Nothing
  else if same then Record
  else if not here.changed then Take_there
  else if not there.changed then Take_here
  else if not there.present then Take_here (* edited here, removed there: kept *)
  else if not here.present then Take_there (* removed here, edited there: kept *)
  else if first then if prefer_here then Take_here else Take_there
  else Conflict
