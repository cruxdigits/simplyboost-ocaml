(** Official OCaml webhook signature-header parsing, replay-window validation,
    and lead-score helpers for SimplyBoost (https://simplyboost.io). *)

type signature_header = {
  timestamp : int64;
  v1 : string;
}

type lead_tier = Cold | Warm | Hot

val default_base_url : string
val default_tolerance_seconds : int64

val parse_signature_header : string -> (signature_header, string) result
val is_timestamp_within_tolerance : now:int64 -> timestamp:int64 -> tolerance:int64 -> bool
val build_signing_payload : timestamp:int64 -> body:string -> string
val constant_time_equal : string -> string -> bool
val lead_tier : int -> lead_tier
