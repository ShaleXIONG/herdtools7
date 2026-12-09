module type S = sig
  type gcs
  val pp_gcs : gcs -> string
  val compare_gcs : gcs -> gcs -> int
  val pointer_delta : gcs -> int option
  val is_ret : gcs -> bool
end

module No = struct
  type gcs = unit
  let pp_gcs _ = assert false
  let compare_gcs () () = 0
  let pointer_delta _ = None
  let is_ret _ = false
end
