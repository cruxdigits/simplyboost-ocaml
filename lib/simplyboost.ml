type signature_header = {
  timestamp : int64;
  v1 : string;
}

type lead_tier = Cold | Warm | Hot

let default_base_url = "https://simplyboost.io"
let default_tolerance_seconds = 300L

let is_hex_digit c =
  (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f') || (c >= 'A' && c <= 'F')

let parse_signature_header header =
  let parts = String.split_on_char ',' header in
  let fields =
    List.filter_map
      (fun part ->
        match String.index_opt part '=' with
        | None -> None
        | Some i ->
            let k = String.trim (String.sub part 0 i) in
            let v = String.trim (String.sub part (i + 1) (String.length part - i - 1)) in
            Some (k, v))
      parts
  in
  match (List.assoc_opt "t" fields, List.assoc_opt "v1" fields) with
  | None, _ -> Error "missing t field"
  | _, None -> Error "missing v1 field"
  | Some t_str, Some v1_raw -> (
      match Int64.of_string_opt t_str with
      | None -> Error "invalid timestamp"
      | Some timestamp ->
          let v1 = String.lowercase_ascii v1_raw in
          let len = String.length v1 in
          let all_hex =
            let rec loop i =
              if i >= len then true
              else if is_hex_digit v1.[i] then loop (i + 1)
              else false
            in
            loop 0
          in
          if len = 64 && all_hex then Ok { timestamp; v1 }
          else Error "malformed v1 signature")

let is_timestamp_within_tolerance ~now ~timestamp ~tolerance =
  Int64.abs (Int64.sub now timestamp) <= tolerance

let build_signing_payload ~timestamp ~body =
  Int64.to_string timestamp ^ "." ^ body

let constant_time_equal a b =
  let la = String.length a in
  let lb = String.length b in
  if la <> lb then false
  else
    let acc = ref 0 in
    for i = 0 to la - 1 do
      acc := !acc lor (Char.code a.[i] lxor Char.code b.[i])
    done;
    !acc = 0

let lead_tier score =
  let clamped = max 0 (min 100 score) in
  if clamped >= 70 then Hot
  else if clamped >= 40 then Warm
  else Cold
