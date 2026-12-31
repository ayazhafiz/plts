(* Addresses count elements. Axis 0 names the outermost loop. *)
type t =
  | Int of int
  | Axis of int
  | Add of t * t
  | Scale of t * int
  | Div of t * int
  | Mod of t * int
[@@deriving show]

let int n = Int n
let axis i = Axis i
let add m n = Add (m, n)
let scale m n = Scale (m, n)
let div m n = Div (m, n)
let mod_ m n = Mod (m, n)
let valid_denom d = if d <= 0 then invalid_arg "must be >0"

let eval (ns : int list) (t : t) : int =
  let rec go = function
    | Int n -> n
    | Axis i -> List.nth ns i
    | Add (x, y) -> go x + go y
    | Scale (x, n) -> go x * n
    | Div (x, n) ->
        valid_denom n;
        go x / n
    | Mod (x, n) ->
        valid_denom n;
        go x mod n
  in
  go t

let emit (vs : string list) (t : t) : string =
  let open Printf in
  let rec go = function
    | Int n -> string_of_int n
    | Axis i -> List.nth vs i
    | Add (x, y) -> sprintf "(%s + %s)" (go x) (go y)
    | Scale (x, n) -> sprintf "(%s * %d)" (go x) n
    | Div (x, n) ->
        valid_denom n;
        sprintf "(%s / %d)" (go x) n
    | Mod (x, n) ->
        valid_denom n;
        sprintf "(%s %% %d)" (go x) n
  in
  go t

(* 7B3. Lower views forwards, but translate each read back to its source.
   Given dense x [2;3], y = transpose x, w = reshape y [6], z = relu w:

     w[4] -> y[2,0]     -> x[0,2]     -> offset 2
     w[i] -> y[i/2,i%2] -> x[i%2,i/2] -> (i%2)*3 + i/2

   Reshape produces [Div (Axis 0, 2); Mod (Axis 0, 2)] after simplification.
   Transpose swaps those trees. Only the dense base uses strides [3;1].
   Index.emit ["i"] on Add (Scale (Mod (Axis 0, 2), 3), Div (Axis 0, 2))
   gives the subscript in the target loop for 7B5:

     for (int i = 0; i < 6; ++i) {
       float value = x[(((i % 2) * 3) + (i / 2))];
       z[i] = value > 0 ? value : 0;
     }

   General case: reshape [2;3;4] to [6;4]. Ravel destination [i;j] to
   p = 4*i + j, then unravel p in the source's logical row-major order.
   Each axis of extent d and canonical stride s gets (p / s) % d.
   At [4;2], p = 18, giving [1;1;2]. Even for a transposed source these
   are logical coordinates; the preceding view handles its own mapping. *)
let reshape ~(src : Tensor.shape) ~(dst : Tensor.shape) (dst_coords : t list) :
    t list =
  let src_strides = Tensor.strides src and dst_strides = Tensor.strides dst in
  (* consider reshape ~src:[3;2] ~dst:[6] [Axis 0]
       src_strides = [2; 1]; dst_strides = [1]
        raveled to dst is ravel = (Axis 0) * 1
  *)
  let ravel =
    List.map2 scale dst_coords dst_strides |> List.fold_left add (int 0)
  in
  (* unravel is coord_i = \floor (ravel/s_i) % mod d_i
       where
       axis  dimension  stride
       0     3          2
       1     2          1
  *)
  let unravel_coords =
    List.map2 (fun si di -> mod_ (div ravel si) di) src_strides src
  in
  unravel_coords

let permute (dst_perm : int list) (dst : t list) : t list =
  let src = Array.init (List.length dst) (fun _ -> int (-1)) in
  List.iter2 (fun i e -> src.(i) <- e) dst_perm dst;
  Array.to_list src

let expand ~(src : Tensor.shape) (coords : t list) : t list =
  List.drop (List.length coords - List.length src) coords
  |> List.map2 (fun d c -> if d = 1 then int 0 else c) src

(* Each constructor consumes simplified children and returns inclusive bounds. *)
type analyzed = { expr : t; lo : int; hi : int }

let ranged expr lo hi = { expr = (if lo = hi then Int lo else expr); lo; hi }

let simplify_add a b =
  match (a.expr, b.expr) with
  | Int 0, _ -> b
  | _, Int 0 -> a
  | (Scale (Div (x, d), s), Mod (y, m) | Mod (y, m), Scale (Div (x, d), s))
    when d = s && d = m && x = y ->
      (* The sum's bounds still cover x, without another walk over x. *)
      ranged x (a.lo + b.lo) (a.hi + b.hi)
  | _ -> ranged (Add (a.expr, b.expr)) (a.lo + b.lo) (a.hi + b.hi)

let simplify_scale a n =
  if n = 1 then a else ranged (Scale (a.expr, n)) (a.lo * n) (a.hi * n)

let simplify_div a n =
  valid_denom n;
  if n = 1 then a else ranged (Div (a.expr, n)) (a.lo / n) (a.hi / n)

let simplify_mod a n =
  valid_denom n;
  if a.hi < n then a
  else if a.lo / n = a.hi / n then
    ranged (Mod (a.expr, n)) (a.lo mod n) (a.hi mod n)
  else ranged (Mod (a.expr, n)) 0 (n - 1)

let analyze (shape : Tensor.shape) t =
  let shape = Array.of_list shape in
  let rec go = function
    | Int n -> ranged (Int n) n n
    | Axis i -> ranged (Axis i) 0 (shape.(i) - 1)
    | Add (x, y) -> simplify_add (go x) (go y)
    | Scale (x, n) -> simplify_scale (go x) n
    | Div (x, n) -> simplify_div (go x) n
    | Mod (x, n) -> simplify_mod (go x) n
  in
  go t

let bounds shape t =
  let a = analyze shape t in
  (a.lo, a.hi)

let simplify shape t = (analyze shape t).expr

(* 7B51. Each old axis has a replacement in the new loop's vocabulary. *)
let substitute (coords : t list) (address : t) : t =
  (* replace coordinate expressions in the address. *)
  let rec go = function
    | Int n -> Int n
    | Axis i -> List.nth coords i
    | Add (m, n) -> Add (go m, go n)
    | Scale (m, n) -> Scale (go m, n)
    | Div (m, n) -> Div (go m, n)
    | Mod (m, n) -> Mod (go m, n)
  in
  go address

(* 7B52. Returns the step about one axis. `None` means the step is unknown. *)
let step (axis : int) (address : t) : int option =
  let combine op a b =
    match (a, b) with
    | None, _ | _, None -> None
    | Some m, Some n -> Some (op m n)
  in
  let rec go = function
    | Int _ -> Some 0
    | Axis i -> if i = axis then Some 1 else Some 0
    | Add (m, n) -> combine ( + ) (go m) (go n)
    | Scale (m, n) -> combine ( * ) (go m) (Some n)
    | Div (m, n) ->
        Option.bind (go m) (fun m -> if m mod n = 0 then Some (m / n) else None)
    | Mod (m, n) ->
        Option.bind (go m) (fun m -> if m mod n = 0 then Some 0 else None)
  in
  go address
