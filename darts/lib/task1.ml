open Types

(* Enumerate every ordered checkout of at most three darts. The first dart is
   drawn from [double_throws], so the last dart of the accumulated sequence is
   always a valid double; the remaining darts may be any legal throw. *)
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
            | []-> List.flatten (List.map (fun thr -> compute (thr::seq) (targ - get_throw_points thr) (len-1)) double_throws)(*Start from last throw*)
            | _::_-> List.flatten (List.map (fun thr -> compute (thr::seq) (targ - get_throw_points thr) (len-1)) valid_throws)(*Remaining throw*)
      in 
        compute [] score 3