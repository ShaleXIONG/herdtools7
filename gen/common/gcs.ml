module type S = sig
  type gcs
  val pp_gcs : gcs -> string
  val compare_gcs : gcs -> gcs -> int
end

module No = struct
  type gcs = unit
  let pp_gcs _ = assert false
  let compare_gcs () () = 0
end
