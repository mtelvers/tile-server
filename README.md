# GeoTessera Tile Server

OCaml tile server for browsing geospatial embedding tiles from a Parquet file.

## Quick Start

```bash
docker compose up -d
```

Access at http://localhost:8080

## API Endpoints

- `GET /` - Service info
- `GET /years` - Available years
- `GET /stats?year=YYYY` - Coverage statistics
- `GET /tiles?minx=&miny=&maxx=&maxy=&year=&limit=` - Tiles in bounding box
- `GET /density?year=&resolution=` - Tile density grid

## Development

```bash
opam install . --deps-only
dune build
PARQUET_FILE=registry.parquet PORT=8084 ./_build/default/tile_server.exe
```
