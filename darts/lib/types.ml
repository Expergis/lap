(* types.ml *)
type throw = S of int | D of int | T of int
type checkout = throw list
type checkouts = checkout list

let get_throw_weight throw =
  match throw with
| S _ -> 1
| D _ -> 2
| T _ -> 3;;

let rec get_checkout_weight_diff chk1 chk2 =
  match chk1,chk2 with
  | [],[]-> 0
  | h1::t1,h2::t2 -> let diff = get_throw_weight h1 - get_throw_weight h2 in
                          diff + get_checkout_weight_diff t1 t2           
  | [],_::_ -> -1
  | _::_,[]-> 1

let get_throw_points (throw: throw) = match throw with
| S x -> x
| D x -> 2*x
| T x -> 3*x;;

let single_throws = List.init 20 (fun i -> S (i+1)) @ [S 25];;

let double_throws = List.init 20 (fun i -> D (i+1)) @ [D 25];;

let all_throws = 
  let singles_doubles = single_throws @ double_throws in
    singles_doubles @ List.init 20 (fun i -> T (i+1));;

