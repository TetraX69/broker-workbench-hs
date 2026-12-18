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

### Published image (GitHub Container Registry)

Every push to `main` runs the workflow in `.github/workflows/docker-publish.yml`. It builds the image and publishes it to GitHub Container Registry as:

* `ghcr.io/tetrax69/broker-workbench-hs:latest` (the newest build of `main`)
* `ghcr.io/tetrax69/broker-workbench-hs:<commit id>` (one tag per build, for rolling back)

You can also run it by hand: on GitHub open **Actions**, choose **Publish Docker image**, then **Run workflow**. A build takes a long time the first time, because every library is compiled. The workflow keeps Docker's layers in GitHub's cache, so the GHC and cabal install is reused; the libraries are recompiled whenever the source changes. The image is built by GitHub, so it costs nothing on a public repository.

**Let Railway pull it.** A newly published package starts out private. Pick one:

1. **Make the package public (simplest).** On GitHub open your profile, **Packages**, then `broker-workbench-hs`, then **Package settings**, scroll to **Danger Zone**, choose **Change visibility** and select **Public**. Anyone can then download the image, so it must contain nothing secret. It does not: the access code is set on the platform and never stored in the image.
2. **Keep it private and give Railway a read-only token.** On GitHub create a classic personal access token (**Settings, Developer settings, Personal access tokens, Tokens (classic)**) with only the `read:packages` permission. In Railway, set the service's image to `ghcr.io/tetrax69/broker-workbench-hs:latest` and add the registry credentials: username is your GitHub username, password is the token. Treat the token like a password and set an expiry.

### Deploying on Railway

1. In Railway create a new project, choose **Deploy from Docker Image** and enter `ghcr.io/tetrax69/broker-workbench-hs:latest`.
2. Under **Variables** set `ACCESS_CODE` to a long random value. Do not set `PORT`; Railway sets it and the engine follows it.
3. Keep the service private: do not generate a public domain. Other services in the same Railway project reach it over the private network, at the address Railway shows for the service (for example `http://broker-workbench-hs.railway.internal:<PORT>`; use the port Railway gives it).
4. Give the workbench server the same code: `HASKELL_API_URL` is that private address and `HASKELL_ACCESS_CODE` is the same value as the engine's `ACCESS_CODE`.
5. Set the service's health check path to `/health`.
6. To update, push to `main`. Once the workflow has finished, redeploy the service so Railway pulls the new `latest`. To go back, deploy an earlier `<commit id>` tag instead.

### Deploying to Render

Create a **Web Service** from this repository and let Render use the `Dockerfile` at the root, or point it at the published image. Set `ACCESS_CODE`, leave `PORT` alone and set the health check path to `/health`.

## Tests

`cabal test` runs the whole suite. Please run `cabal build` and `cabal test` before every change.
