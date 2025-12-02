type tile = {
  id : string;
  lat : float;
  lon : float;
  year : int;
  file_size_mb : float;
  hash : string;
}
[@@deriving yojson]

type geometry = {
  type_ : string; [@key "type"]
  coordinates : float list list list;
}
[@@deriving yojson]

type feature = {
  type_ : string; [@key "type"]
  geometry : geometry;
  properties : Yojson.Safe.t;
}
[@@deriving yojson]

type feature_collection = {
  type_ : string; [@key "type"]
  features : feature list;
}
[@@deriving yojson]

type bounds = {
  min_lon : float;
  max_lon : float;
  min_lat : float;
  max_lat : float;
}
[@@deriving yojson]

type stats_response = {
  stat_year : int; [@key "year"]
  tile_count : int;
  stat_bounds : bounds; [@key "bounds"]
  total_size_gb : float;
}
[@@deriving yojson]

type years_response = { available_years : int list [@key "years"] } [@@deriving yojson]

type tile_db = {
  tiles : tile array;
  years : int list;
}

let tile_size = 0.1

module GridMap = Map.Make (struct
  type t = float * float

  let compare = compare
end)

let empty_bounds = { min_lon = 0.; max_lon = 0.; min_lat = 0.; max_lat = 0. }
let initial_bounds = { min_lon = 180.; max_lon = -180.; min_lat = 90.; max_lat = -90. }
let expand_bounds b t = { min_lon = min b.min_lon t.lon; max_lon = max b.max_lon t.lon; min_lat = min b.min_lat t.lat; max_lat = max b.max_lat t.lat }
let tile_intersects_bbox ~minx ~miny ~maxx ~maxy t = t.lon < maxx && t.lon +. tile_size > minx && t.lat < maxy && t.lat +. tile_size > miny

let grid_cell ~resolution t =
  let grid_lon = floor (t.lon /. resolution) *. resolution in
  let grid_lat = floor (t.lat /. resolution) *. resolution in
  (grid_lon, grid_lat)

let truncate_hash hash = String.sub hash 0 (min 12 (String.length hash))

let make_polygon lon lat size =
  { type_ = "Polygon"; coordinates = [ [ [ lon; lat ]; [ lon +. size; lat ]; [ lon +. size; lat +. size ]; [ lon; lat +. size ]; [ lon; lat ] ] ] }

let tile_to_feature t = { type_ = "Feature"; geometry = make_polygon t.lon t.lat tile_size; properties = tile_to_yojson t }

let density_to_feature ~resolution (grid_lon, grid_lat) count =
  { type_ = "Feature"; geometry = make_polygon grid_lon grid_lat resolution; properties = `Assoc [ ("count", `Int count) ] }

let load_parquet filename =
  Printf.printf "Loading %s...\n%!" filename;
  let table = Arrow.Parquet_reader.table filename in
  let num_rows = Arrow.Wrapper.Table.num_rows table in
  Printf.printf "Loaded %d rows\n%!" num_rows;
  let lats = Arrow.Wrapper.Column.read_float table ~column:(`Name "lat") in
  let lons = Arrow.Wrapper.Column.read_float table ~column:(`Name "lon") in
  let years_col = Arrow.Wrapper.Column.read_int table ~column:(`Name "year") in
  let file_sizes = Arrow.Wrapper.Column.read_int table ~column:(`Name "file_size") in
  let hashes = Arrow.Wrapper.Column.read_utf8 table ~column:(`Name "hash") in
  let tiles =
    Array.init num_rows (fun i ->
        {
          id = Printf.sprintf "grid_%.2f_%.2f" lons.(i) lats.(i);
          lat = lats.(i);
          lon = lons.(i);
          year = years_col.(i);
          file_size_mb = float_of_int file_sizes.(i) /. 1e6;
          hash = truncate_hash hashes.(i);
        })
  in
  let years =
    tiles |> Array.to_seq |> Seq.map (fun t -> t.year) |> Seq.fold_left (fun acc y -> if List.mem y acc then acc else y :: acc) [] |> List.sort compare
  in
  Printf.printf "Years: %s\n%!" (years |> List.map string_of_int |> String.concat ", ");
  { tiles; years }

let get_param uri name = Uri.get_query_param uri name
let get_float_param uri name ~default = get_param uri name |> Option.map float_of_string_opt |> Option.join |> Option.value ~default
let get_int_param uri name ~default = get_param uri name |> Option.map int_of_string_opt |> Option.join |> Option.value ~default

let json_headers =
  Cohttp.Header.of_list
    [
      ("Content-Type", "application/json"); ("Access-Control-Allow-Origin", "*"); ("Access-Control-Allow-Methods", "GET"); ("Access-Control-Allow-Headers", "*");
    ]

let respond_json json =
  let body = Yojson.Safe.to_string json in
  Cohttp_lwt_unix.Server.respond_string ~status:`OK ~headers:json_headers ~body ()

let respond_not_found () = Cohttp_lwt_unix.Server.respond_string ~status:`Not_found ~headers:json_headers ~body:{|{"error": "not found"}|} ()
let respond_options () = Cohttp_lwt_unix.Server.respond_string ~status:`OK ~headers:json_headers ~body:"" ()
let respond_method_not_allowed () = Cohttp_lwt_unix.Server.respond_string ~status:`Method_not_allowed ~body:"Method not allowed" ()

let handle_root () =
  `Assoc [
    ("service", `String "GeoTessera Tile Server (OCaml)");
    ("endpoints", `Assoc [
      ("/years", `String "List available years");
      ("/stats", `String "Get coverage statistics");
      ("/tiles", `String "Get tiles for bounding box");
      ("/density", `String "Get tile density grid");
    ]);
  ]
  |> respond_json

let handle_years db = { available_years = db.years } |> years_response_to_yojson |> respond_json

let handle_stats db uri =
  let year = get_int_param uri "year" ~default:2024 in
  let matching = db.tiles |> Array.to_seq |> Seq.filter (fun t -> t.year = year) |> List.of_seq in
  let count = List.length matching in
  let total_mb = List.fold_left (fun acc t -> acc +. t.file_size_mb) 0. matching in
  let total_gb = total_mb /. 1000. in
  let b =
    match matching with
    | [] -> empty_bounds
    | _ -> List.fold_left expand_bounds initial_bounds matching
  in
  { stat_year = year; tile_count = count; stat_bounds = b; total_size_gb = floor ((total_gb *. 100.) +. 0.5) /. 100. }
  |> stats_response_to_yojson |> respond_json

let handle_tiles db uri =
  let minx = get_float_param uri "minx" ~default:(-180.) in
  let miny = get_float_param uri "miny" ~default:(-90.) in
  let maxx = get_float_param uri "maxx" ~default:180. in
  let maxy = get_float_param uri "maxy" ~default:90. in
  let year = get_int_param uri "year" ~default:2024 in
  let limit = get_int_param uri "limit" ~default:5000 in
  let features =
    db.tiles |> Array.to_seq
    |> Seq.filter (fun t -> t.year = year)
    |> Seq.filter (tile_intersects_bbox ~minx ~miny ~maxx ~maxy)
    |> Seq.take limit |> Seq.map tile_to_feature |> List.of_seq
  in
  { type_ = "FeatureCollection"; features } |> feature_collection_to_yojson |> respond_json

let handle_density db uri =
  let year = get_int_param uri "year" ~default:2024 in
  let resolution = get_float_param uri "resolution" ~default:5.0 in
  let grid =
    db.tiles |> Array.to_seq
    |> Seq.filter (fun t -> t.year = year)
    |> Seq.fold_left
         (fun acc t ->
           let key = grid_cell ~resolution t in
           let count = GridMap.find_opt key acc |> Option.value ~default:0 in
           GridMap.add key (count + 1) acc)
         GridMap.empty
  in
  let features = grid |> GridMap.bindings |> List.map (fun (coords, count) -> density_to_feature ~resolution coords count) in
  { type_ = "FeatureCollection"; features } |> feature_collection_to_yojson |> respond_json

let route db uri =
  match Uri.path uri with
  | "/" -> handle_root ()
  | "/years" -> handle_years db
  | "/stats" -> handle_stats db uri
  | "/tiles" -> handle_tiles db uri
  | "/density" -> handle_density db uri
  | _ -> respond_not_found ()

let make_callback db _conn req _body =
  let uri = Cohttp.Request.uri req in
  let meth = Cohttp.Request.meth req in
  Printf.printf "%s %s\n%!" (Cohttp.Code.string_of_method meth) (Uri.path uri);
  match meth with
  | `GET -> route db uri
  | `OPTIONS -> respond_options ()
  | _ -> respond_method_not_allowed ()

let () =
  let parquet_file = Sys.getenv_opt "PARQUET_FILE" |> Option.value ~default:"registry.parquet" in
  let port = Sys.getenv_opt "PORT" |> Option.map int_of_string_opt |> Option.join |> Option.value ~default:8000 in
  let db = load_parquet parquet_file in
  Printf.printf "Starting server on port %d...\n%!" port;
  Cohttp_lwt_unix.Server.create ~mode:(`TCP (`Port port)) (Cohttp_lwt_unix.Server.make ~callback:(make_callback db) ()) |> Lwt_main.run
