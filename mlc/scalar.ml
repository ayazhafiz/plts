(* 1A: choose a representation. A binding supplies a value for an input slot. *)
type expr = unit

let input (_ : int) : expr = failwith "1A: input slot"
let const (_ : float) : expr = failwith "1A: constant"
let add (_ : expr) (_ : expr) : expr = failwith "1A: add"
let mul (_ : expr) (_ : expr) : expr = failwith "1A: multiply"
let eval (_ : float array) (_ : expr) : float = failwith "1A: interpreter"
let size (_ : expr list) : int = failwith "1A: count distinct reachable nodes"

(* 1B: return expressions, in the order of the requested input slots. *)
let gradient (_ : expr) ~wrt:(_ : expr list) : expr list =
  failwith "1B: reverse mode"

let simplify (_ : expr) : expr = failwith "1C: simplify the graph"

(* 1D: [w; b; x1; y1; x2; y2; x3; y3] -> [loss; dw; db; next_w; next_b] *)
let line_step () : expr list = failwith "1D: build the training graph"
let emit_c (_ : expr list) : string = failwith "1D: emit C99"
