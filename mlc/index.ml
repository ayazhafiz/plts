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

(* Inclusive endpoints. *)
let analyze (shape : Tensor.shape) (t : t) : t * (int * int) =
  let zero = (int 0, (0, 0)) in
  let shape = Array.of_list shape in
  let rec go t =
    match t with
    | Int n -> (t, (n, n))
    | Axis i -> (t, (0, shape.(i) - 1))
    | Add (m, n) -> (
        match (go m, go n) with
        | m, (_, (0, 0)) | (_, (0, 0)), m -> m
        | (m, (l, u)), (n, (l', u')) -> (add m n, (l + l', u + u')))
    | Scale (m, 1) -> go m
    | Scale (_, 0) -> zero
    | Scale (m, n) ->
        let m, (l, u) = go m in
        (scale m n, (l * n, u * n))
    | Div (m, 1) -> go m
    | Div (m, n) ->
        let m, (l, u) = go m in
        if u < n then zero else (div m n, (l / n, u / n))
    | Mod (_, 1) -> zero
    | Mod (m, n) ->
        let m, (l, u) = go m in
        if u < n then (m, (l, u)) else (mod_ m n, (0, n - 1))
  in
  go t

let bounds (shape : Tensor.shape) (t : t) : int * int = analyze shape t |> snd
let simplify (shape : Tensor.shape) (t : t) : t = analyze shape t |> fst
