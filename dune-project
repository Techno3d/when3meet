(lang dune 3.24)

(name when3meet)

(generate_opam_files true)

(source
 (github Techno3d/when3meet))

(authors "Team 11: John Street")

(package
 (name when3meet)
 (synopsis "Find group meeting times in the terminal")
 (description "Share calendars in a WebSocket room and edit weekly availability in the terminal.")
 (depends
  (ocaml (>= 5.3)) yojson ptime timedesc (icalendar (= 0.1.13)) notty
  ppx_deriving_yojson lwt lwt_ppx websocket websocket-lwt-unix
  conduit-lwt-unix uri ipaddr mirage-crypto-rng (ounit2 :with-test)))

; See the complete stanza docs at https://dune.readthedocs.io/en/stable/reference/dune-project/index.html
