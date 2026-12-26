type params = { w : float; b : float }
type batch = (float * float) list

let loss (_ : params) (_ : batch) : float = failwith "0A: sum squared errors"

let gradient (_ : params) (_ : batch) : params = failwith "0B: differentiate by hand"

let step ~lr:(_ : float) (_ : params) (_ : batch) : params = failwith "0C: one update"
