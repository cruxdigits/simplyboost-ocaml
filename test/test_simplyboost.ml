let () =
  let hex64 = String.make 64 'a' in
  let header = "t=1700000000,v1=" ^ hex64 in
  (match Simplyboost.parse_signature_header header with
  | Ok { timestamp = 1700000000L; v1 } when v1 = hex64 -> ()
  | _ -> failwith "parse_signature_header failed");
  assert (Simplyboost.is_timestamp_within_tolerance ~now:1700000060L ~timestamp:1700000000L ~tolerance:300L);
  assert (not (Simplyboost.is_timestamp_within_tolerance ~now:1700000400L ~timestamp:1700000000L ~tolerance:300L));
  assert (Simplyboost.build_signing_payload ~timestamp:1700000000L ~body:"{}" = "1700000000.{}");
  assert (Simplyboost.constant_time_equal hex64 hex64);
  assert (not (Simplyboost.constant_time_equal hex64 (String.make 64 'b')));
  assert (Simplyboost.lead_tier 85 = Simplyboost.Hot);
  assert (Simplyboost.lead_tier 50 = Simplyboost.Warm);
  assert (Simplyboost.lead_tier 10 = Simplyboost.Cold);
  print_endline "OCAML_TESTS_PASSED"
