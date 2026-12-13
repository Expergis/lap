open Types

(* Two checkouts are equivalent when they use the same darts in a different
   order, except that the final dart is significant. [comp_sorted] therefore
   compares the final dart first and then the two leading darts as an
   unordered multiset. *)
let comp_thr t1 t2 = 
  let diff = get_throw_points t1 - get_throw_points t2 in
  if diff <> 0 then
    diff
  else
    get_throw_weight t1 - get_throw_weight t2 ;;

let rec final_thr_diff l1 l2 = 
  match l1, l2 with
        | [], [] -> 0
        | [x1],[x2]-> let diff = get_throw_points x1 - get_throw_points x2 in
                        if diff <> 0 then
                          diff
                        else
                          get_throw_weight x1 - get_throw_weight x2
        | h1::t1, h2::t2 -> final_thr_diff t1 t2
        | [], _::_ -> -1
        | _::_, [] -> 1;;

let comp_sorted c1 c2 = 
  let len_dif = List.length c1 - List.length c2 in
  if len_dif <> 0 then
    len_dif
  else 
    let f_thr_diff = final_thr_diff c1 c2 in (*If the final throw is the same*)
    if f_thr_diff <> 0 then
      f_thr_diff
    else
      let rec aux l1 l2 = 
        match l1, l2 with
            | [], [] -> 0
            | h1::t1, h2::t2 -> if h1 = h2 then
                                  aux t1 t2
                                else
                                  let diff = get_throw_points h1 - get_throw_points h2 in
                                  if diff <> 0 then
                                    diff
                                  else
                                    get_throw_weight h1 - get_throw_weight h2
            | [], _::_ -> -1
            | _::_, [] -> 1
      in (*Invert list, ignore head (final throw) order and check if the elements are the same*) 
        aux (List.sort comp_thr (List.tl (List.rev c1))) (List.sort comp_thr (List.tl (List.rev c2)))

let compute_checkouts (score : int) : checkouts =
    if score > 170 || score < 0 then 
      [[]]
  else
    let valid_throws = all_throws in
      let rec compute seq targ len = 
        if targ < 0 || len < 0 then
          []
        else if targ = 0 && len >= 0 then
          [seq]         
        else match seq with
            | []-> let res = List.flatten (
              List.map (fun thr -> compute (thr::seq) (targ - get_throw_points thr) (len-1)) double_throws)  in
              List.sort_uniq comp_sorted res  
            | _::_-> List.flatten (
              List.map (fun thr -> compute (thr::seq) (targ - get_throw_points thr) (len-1)) valid_throws)
      in 
        compute [] score 3;;