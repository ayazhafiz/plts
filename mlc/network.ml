type matrix = float array array
type params = { w : matrix; b : float array; v : matrix; c : float array }

let predict (_ : params) (_ : matrix) : matrix = failwith "0D: two layers"

let loss (_ : params) (_ : matrix) (_ : matrix) : float = failwith "0D: half sum of squares"

let gradient (_ : params) (_ : matrix) (_ : matrix) : params = failwith "0E: backward pass"

let step ~lr:(_ : float) (_ : params) (_ : matrix) (_ : matrix) : params =
  failwith "0F: simultaneous update"
