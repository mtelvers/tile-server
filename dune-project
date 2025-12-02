(lang dune 3.0)
(name tile_server)
(generate_opam_files true)

(package
 (name tile_server)
 (synopsis "GeoTessera Tile Server")
 (depends
  (ocaml (>= 5.1.0))
  dune
  arrow
  cohttp-lwt-unix
  yojson
  lwt
  ppx_deriving_yojson))
