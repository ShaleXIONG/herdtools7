module type S = sig
  type gcs
  val pp_gcs : gcs -> string
  val compare_gcs : gcs -> gcs -> int
  (* None for accesses that do not use the GCS pointer. *)
  val pointer_delta : gcs -> int option
  val is_ret : gcs -> bool
end

module No : S with type gcs = unit
