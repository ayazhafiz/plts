(* Addresses count elements. Axis 0 names the outermost loop. *)
type t =
  | Int of int
  | Axis of int
  | Add of t * t
  | Scale of t * int
  | Div of t * int
  | Mod of t * int
[@@deriving show]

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
let reshape ~src:(_ : Tensor.shape) ~dst:(_ : Tensor.shape) (_ : t list) :
    t list =
  failwith "7B3: reshape coordinates"

let permute (_ : int list) (_ : t list) : t list =
  failwith "7B3: permute coordinates"

let expand ~src:(_ : Tensor.shape) (_ : t list) : t list =
  failwith "7B3: expand coordinates"

(* Inclusive endpoints. *)
let bounds (_ : Tensor.shape) (_ : t) : int * int = failwith "7B4: bounds"
let simplify (_ : Tensor.shape) (_ : t) : t = failwith "7B4: simplify"
