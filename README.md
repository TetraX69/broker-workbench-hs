# Broker Workbench engine (Haskell)

The calculation engine behind the North American Commercial Property Broker Workbench: Statement of Values and TIV, layered and shared towers, signing, pricing, surplus lines tax, post-bind endorsements and claim recovery. It is a stateless HTTP JSON service: you send it figures, it sends back exact-to-the-cent answers. Every endpoint is described in [API.md](API.md); a plain-English map of the code is in [ARCHITECTURE.md](ARCHITECTURE.md).

## Run it from source

```bash
cabal build
cabal test
ACCESS_CODE=choose-a-code cabal run broker-workbench-hs
```

It listens on `127.0.0.1:8080` unless you set `HOST` and `PORT`.

## Run it in Docker

The `Dockerfile` builds the engine in one stage (GHC 9.10.3 and cabal 3.16.1, installed with GHCup) and ships only the compiled program in a small `debian:bookworm-slim` image. The first build compiles every library and takes a good while; later builds reuse Docker's cache until the source changes.

Build the image:

```bash
docker build -t broker-workbench-hs .
```

Run it:

```bash
docker run --rm -p 8080:8080 -e ACCESS_CODE=choose-a-long-random-code broker-workbench-hs
```

Check that it is up (this needs no access code):

```bash
curl http://127.0.0.1:8080/health
```

Call an endpoint with the code:

```bash
curl -X POST -H "X-Access-Code: choose-a-long-random-code" -H "Content-Type: application/json" -d "{}" http://127.0.0.1:8080/api/quote/calculate
```

### Settings

All settings come from environment variables.

| Variable | Default | What it does |
|---|---|---|
| `PORT` | `8080` | The port to listen on. Render and Railway set this for you; the container follows it. |
| `HOST` | `0.0.0.0` in the image (`127.0.0.1` from source) | The address to listen on. The platform needs `0.0.0.0` to reach the container. |
| `ACCESS_CODE` | none | The code every `/api` call must send (`X-Access-Code` header, or as a Bearer token). Set it on the platform; it is not stored in the image. If it is left unset the engine runs open, so do that only on your own computer. An empty value is refused at start-up. |
| `CORS_ORIGINS` | any | Optional. Comma-separated browser origins allowed to call the engine directly. When a Node server sits in front, you can leave it. |

The image has a Docker `HEALTHCHECK` that calls `GET /health` on whatever `PORT` is set.

### Deploying to Render or Railway

Create a service from this repository and let the platform use the `Dockerfile` at the root. Then set one variable, `ACCESS_CODE`, to a long random value. Do not set `PORT` unless you must; the platform sets it. Point the platform's health check at `/health`. Keep the engine private where the platform allows it, and give the same code to the server that calls it (`HASKELL_ACCESS_CODE` in the workbench server).

## Tests

`cabal test` runs the whole suite. Please run `cabal build` and `cabal test` before every change.
