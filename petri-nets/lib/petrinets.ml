open Utils

type place = {name_p: string ; tokenCap : int; numToken : int}

and transition = {name_t: string}

and arc = {place: string; transition: transition; weight: int; direction:char (* O or I *)}

type petri_net = EMPTY | PETRI of place list * transition list * arc list

let empty = EMPTY

let places = function
| EMPTY -> []
| PETRI (pl_l,_,_) -> pl_l

let transitions = function
| EMPTY -> []
| PETRI (_,tr_l,_) -> tr_l

let arcs = function
| EMPTY -> []
| PETRI (_,_,arc_l) -> arc_l

let compare_places p1 p2 = 
  compare p1.name_p p2.name_p

let compare_transitions t1 t2 = 
  compare t1.name_t t2.name_t

let compare_arcs a1 a2 = (*compare first the direction, then place, then transition*)
  let c1 = compare a1.direction a2.direction in
  let c2 = compare a1.place a2.place in 
  let c3 = compare a1.transition a2.transition in
  if c1 <> 0 then c1 else if c2 <> 0 then c2 else c3

let mk_place n = { name_p = n ;  tokenCap = 1; numToken = 0 } (*default cap = 1*)

let mk_transition n = { name_t = n } 

let mk_outgoing_arc p t w = { place = p.name_p; transition = t; weight = w; direction = 'O' }

let mk_incoming_arc t p w = { transition = t; place = p.name_p; weight = w; direction = 'I' }

let find_place p pl_l = (*if place with same name found retunrs Some place, else None*)
  List.find_opt (fun x -> compare_places p x = 0) pl_l

let add_place p c t net = 
  let new_p = { p with numToken = t; tokenCap = c } in
  match net with
  | EMPTY -> PETRI ([new_p],[],[])
  | PETRI (l,tr_l,arc_l) -> 
    match find_place p l with
    | None -> PETRI (new_p :: l, tr_l, arc_l) (*add new place *)
    | _ -> let new_l = (*place found -> update place*)
      List.map (fun x -> if compare_places x p = 0 then new_p else x) l in
      PETRI (new_l, tr_l, arc_l)

let find_transition t tr_l = (*same logic as find_place*)
  List.find_opt (fun x -> compare_transitions t x = 0 ) tr_l

let add_transition t net =  (*only add t if not found*)
  match net with
  | EMPTY -> PETRI ([],[t],[])
  | PETRI (pl_l, l, arc_l) -> 
    match find_transition t l with
    | None -> PETRI (pl_l, t :: l, arc_l)
    | _ -> PETRI (pl_l, l, arc_l) (*<- returns same petri, since oldt = newt*)

let add_arc a net = 
match net with
| EMPTY -> None
| PETRI (pl_l, tr_l, arc_l)-> (*only add arc if a.place & a.transition are found*)
  find_place (mk_place a.place) pl_l |>> fun _ -> 
  find_transition a.transition tr_l |>> fun _ ->
    Some (PETRI (pl_l, tr_l, a :: arc_l))

let marking_of_place p net = (*|>> returns Some numToken when found, else returns None*)
  find_place p (places net) |>> (fun f_p -> Some f_p.numToken)

(* returns the list of (place_name, arc_weight) of arcs going into transition t. *)
let preceding_places t net =
  List.fold_left (fun acc a -> if (a.transition = t && a.direction = 'O') then
    (a.place, a.weight) :: acc (*saves weight to avoid more searches*)
  else acc) [] (arcs net)

(* returns the list of (place_name, arc_weight) of the arcs going out of transition t. *)
let succeeding_places t net = 
  List.fold_left (fun acc a -> if (a.transition = t && a.direction = 'I') then
    (a.place, a.weight) :: acc (*saves weight to avoid more searches*)
  else acc) [] (arcs net)

(* checks whether existing place called pl in net has at least n tokens *)
let has_tokens pl net n = 
  match marking_of_place (mk_place pl) net with
  | Some tokens -> tokens >= n
  | None -> false (* Place not found *)

(* checks whether existing place called pl in net can receive n tokens 
without exceeding it's capacity *)
let can_get_tokens pl net n = 
  match find_place (mk_place pl) (places net) with
  | Some p -> p.numToken + n <= p.tokenCap
  | None -> false (* Place not found *)

(*adds n tokens to place pl, assuming can_get_tokens pl n *)
let add_tokens pl n = { pl with numToken = pl.numToken + n }

(* removes n tokens from place pl, assuming has_tokens pl n*)
let remove_tokens pl n = { pl with numToken = pl.numToken - n }

(* [prec place] -a1-> | -a2-> [succ place]*)
let is_enabled t net = 
  let prec = preceding_places t net in 
  let succ = succeeding_places t net in
  prec <> [] && succ <> [] (*check that transition has prec and succ places*)
  && List.fold_left (fun acc (p, w) -> (*see if every prec places tokens is valid*)
       acc && has_tokens p net w
     ) true prec
  && List.fold_left (fun acc (p, w) -> (*see if every succ places tokens is valid*)
       acc && can_get_tokens p net w
     ) true succ

let fire t net =
  let arc_l = arcs net in let tr_l = transitions net in 
  (*check if t exists and is_enabled*)
  find_transition t tr_l |>> fun _ ->
  if not (is_enabled t net) then None else
    let update p = List.fold_left (fun acc a ->
      if compare_arcs a (mk_outgoing_arc acc t 0) = 0 then remove_tokens acc a.weight (*prec*)
      else if compare_arcs a (mk_incoming_arc t acc 0) = 0 then add_tokens acc a.weight (*succ*)
      else acc (*not arcc of p t*)
    ) p arc_l in (*acc start as old p, when p t arcs found, acc saves updated p*)
    Some (PETRI(List.map update (places net), tr_l, arc_l)) (*update each place*)

let fire_all ts net = 
  (*if acc updates to None, when any t not exist/not enabled (|>> fire t = None)*)
  List.fold_left (fun acc t -> acc |>> fire t) (Some net) ts 

let is_stuck net = (*check all transitions are NOT enabeld*)
  List.fold_left (fun acc t -> acc && not(is_enabled t net)) true (transitions net)
