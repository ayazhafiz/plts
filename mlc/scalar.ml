(* 1A: choose a representation. A binding supplies a value for an input slot. *)

type tag = [ `Node of int | `Slot of int ] [@@deriving show]

type 'a op =
  | Slot of int
  | Const of float
  | Add of 'a * 'a
  | Mul of 'a * 'a
  | Matmul of 'a * 'a
  | Permute of 'a * int list
  | Reshape of 'a * int list
  | Windows of 'a * (int * int) * int
  | Fold_windows of 'a * int list * int
  | Relu of 'a
  | Positive of 'a
  | Expand of 'a * int list
  | Sum_to of 'a * int list
[@@deriving show { with_path = false }, map]

type expr = { id : tag; op : expr op } [@@deriving show { with_path = false }]

let dbg show value =
  prerr_endline (show value);
  value

let nid = ref 0

let reify op =
  match op with
  | Slot x ->
      if x < 0 then invalid_arg "x must be >= 0";
      { id = `Slot x; op }
  | _ ->
      incr nid;
      { id = `Node !nid; op }

let input x = reify (Slot x)
let const (c : float) : expr = reify @@ Const c
let add (a : expr) (b : expr) : expr = reify @@ Add (a, b)
let mul (a : expr) (b : expr) : expr = reify @@ Mul (a, b)
let sub a b = add a (mul b (const (-1.)))

(* One memo table per pass. All roots passed to the same visitor share it. *)
let memo_fold apply =
  let results = Hashtbl.create 10 in
  let rec visit { id; op } =
    match Hashtbl.find_opt results id with
    | Some r -> r
    | None ->
        let r = apply (map_op visit op) in
        Hashtbl.add results id r;
        r
  in
  visit

let eval (inp : float array) (e : expr) : float =
  let apply = function
    | Slot n -> inp.(n)
    | Const c -> c
    | Add (a, b) -> a +. b
    | Mul (a, b) -> a *. b
    | Matmul _ | Permute _ | Relu _ | Positive _ | Expand _ | Sum_to _
    | Reshape _ | Windows _ | Fold_windows _ ->
        invalid_arg "use Tensor.eval for tensor operations"
  in
  memo_fold apply e

let reverse_topo roots =
  let visited = Hashtbl.create 10 in
  let sort = ref [] in
  let rec walk e =
    if not (Hashtbl.mem visited e.id) then (
      (match e.op with
      | Slot _ | Const _ -> ()
      | Permute (a, _)
      | Relu a
      | Positive a
      | Expand (a, _)
      | Sum_to (a, _)
      | Windows (a, _, _)
      | Fold_windows (a, _, _)
      | Reshape (a, _) ->
          walk a
      | Add (a, b) | Mul (a, b) | Matmul (a, b) ->
          walk a;
          walk b);
      Hashtbl.replace visited e.id ();
      sort := e :: !sort)
  in
  List.iter walk roots;
  !sort

let size roots = List.length (reverse_topo roots)

(* 1B: return expressions, in the order of the requested input slots. *)
let reverse ~zero ~pullback (l : expr) ~(wrt : expr list) : expr list =
  let rev = reverse_topo [ l ] in
  let grads = Hashtbl.create 10 in
  let one = const 1. in
  let get_grad id =
    match Hashtbl.find_opt grads id with Some g -> g | None -> zero id
  in
  let add_grad id e = Hashtbl.replace grads id (add (get_grad id) e) in
  add_grad l.id one;

  let rec go = function
    | [] -> ()
    | e :: rest ->
        let dl_de = get_grad e.id in
        (match e.op with
        | Slot _ ->
            (*dl/dx = dl/de * de/dx; de/dx = 1; nothing to propagate*)
            ()
        | Const _ ->
            (*dl/dx = dl/de * de/dx; de/dx = 0*)
            ()
        | Add (a, b) ->
            (*dl/da = dl/de * de/da; de/da = d/da (a+b) = 1*)
            add_grad a.id dl_de;
            add_grad b.id dl_de
        | Mul (a, b) ->
            (*dl/da = dl/de * de/da; de/da = d/da (a*b) = b*)
            add_grad a.id (mul b dl_de);
            add_grad b.id (mul a dl_de)
        | Matmul _ | Permute _ | Relu _ | Positive _ | Expand _ | Sum_to _
        | Reshape _ | Windows _ | Fold_windows _ ->
            pullback ~add_grad e dl_de);
        go rest
  in
  go rev;
  List.map (fun e -> get_grad e.id) wrt

let gradient l ~wrt =
  let zero = const 0. in
  reverse
    ~zero:(fun _ -> zero)
    ~pullback:(fun ~add_grad:_ _ _ -> invalid_arg "use Tensor.gradient")
    l ~wrt

let simplify roots =
  let fold_literals op f m n =
    let result = f m n in
    if Float.is_finite m && Float.is_finite n && Float.is_finite result then
      const result
    else reify op
  in
  let rewrite = function
    | Mul ({ op = Const 1.; _ }, x) | Mul (x, { op = Const 1.; _ }) -> x
    | Add ({ op = Const m; _ }, { op = Const n; _ }) as op ->
        fold_literals op ( +. ) m n
    | Mul ({ op = Const m; _ }, { op = Const n; _ }) as op ->
        fold_literals op ( *. ) m n
    | op -> reify op
  in
  List.map (memo_fold rewrite) roots

(* Literal identity preserves signed zeros and NaN payloads. *)
module Operations = Hashtbl.Make (struct
  type t = tag op

  let equal a b =
    match (a, b) with
    | Const x, Const y -> Int64.bits_of_float x = Int64.bits_of_float y
    | _ -> a = b

  let hash = function
    | Const x -> Hashtbl.hash (Int64.bits_of_float x)
    | op -> Hashtbl.hash op
end)

let cse roots =
  let canonical = Operations.create 10 in
  let intern op =
    let key = map_op (fun e -> e.id) op in
    match Operations.find_opt canonical key with
    | Some e -> e
    | None ->
        let e = reify op in
        Operations.add canonical key e;
        e
  in
  List.map (memo_fold intern) roots

(* 1D: [w; b; x1; y1; x2; y2; x3; y3] -> [loss; dw; db; next_w; next_b] *)
let line_step () : expr list =
  let w = input 0 and b = input 1 in
  let x1 = input 2 and y1 = input 3 in
  let x2 = input 4 and y2 = input 5 in
  let x3 = input 6 and y3 = input 7 in
  let y1' = add (mul w x1) b in
  let y2' = add (mul w x2) b in
  let y3' = add (mul w x3) b in
  let errors = [ sub y1' y1; sub y2' y2; sub y3' y3 ] in
  let loss =
    List.fold_left (fun acc e -> add acc (mul e e)) (const 0.) errors
  in
  let ds = gradient loss ~wrt:[ w; b ] in
  let dw = List.nth ds 0 and db = List.nth ds 1 in
  let lr = const 0.01 in
  let w' = sub w (mul dw lr) and b' = sub b (mul db lr) in
  [ loss; dw; db; w'; b' ]

(* Name temporaries by schedule position, independent of earlier compilations. *)
let schedule roots =
  let topo = reverse_topo roots |> List.rev in
  let names = Hashtbl.create 16 in
  List.iteri (fun i e -> Hashtbl.add names e.id i) topo;
  let ident ppf = function
    | `Node _ as id -> Format.fprintf ppf "n%d" (Hashtbl.find names id)
    | `Slot n -> Format.fprintf ppf "s%d" n
  in
  (topo, ident)

let emit_c (roots : expr list) : string =
  let open Format in
  let topo, ident = schedule roots in
  let buf = Buffer.create 64 in
  let ppf = Format.formatter_of_buffer buf in
  let op ppf = function
    | Slot n -> fprintf ppf "in[%d][0]" n
    | Const f -> fprintf ppf "%h" f
    | Add (m, n) -> fprintf ppf "%a + %a" ident m.id ident n.id
    | Mul (m, n) -> fprintf ppf "%a * %a" ident m.id ident n.id
    | Matmul _ | Permute _ | Relu _ | Positive _ | Expand _ | Sum_to _
    | Reshape _ | Windows _ | Fold_windows _ ->
        invalid_arg "tensor loops are not implemented in the scalar backend"
  in
  let pp_expr ppf e = fprintf ppf "float %a = %a;" ident e.id op e.op in
  let pp_out ppf (i, e) = fprintf ppf "out[%d][0] = %a;" i ident e.id in
  fprintf ppf
    "@[<v 2>void run(const float *const *in, float *const *out) {@,%a@,%a@]@,}"
    (pp_print_list ~pp_sep:pp_print_cut pp_expr)
    topo
    (pp_print_list ~pp_sep:pp_print_cut pp_out)
    (List.mapi (fun i e -> (i, e)) roots);
  pp_print_flush ppf ();
  Buffer.contents buf
