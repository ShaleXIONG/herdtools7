module type S = sig
  type gcs
  val pp_gcs : gcs -> string
  val compare_gcs : gcs -> gcs -> int
  val pointer_delta : gcs -> int
end

module No : S with type gcs = unit
