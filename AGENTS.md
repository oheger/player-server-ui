# AGENTS.md

## Project
- Scala.js (Scala 3.3.9, sbt 2.1.3) + Vite + Laminar UI for the LineDJ Player Server (`README.adoc`).
- Production build output is `dist/` and is intended to be served by the LineDJ Player Server.

## Commands
- Install JS dependencies once after checkout: `npm install` (required by Vite and the Node/jsdom test preload).
- Dev server (Vite): `npm run dev` (serves UI; real app expects a Player Server backend).
- Scala.js continuous compile (from sbt console): `sbt` then `~fastLinkJS`.
- Run all tests: `sbt test` (also used by GitHub Actions).
- Run one test suite: `sbt "testOnly *DefaultUIModelSpec"` (or `*MainSpec`).
- Production build: `npm run build`.

## Environment / tooling notes
- Java: CI uses Temurin JDK 25 (`.github/workflows/scala.yml`). `README.adoc` notes compilation failures on Java 21+ and recommends 17.x, but this repo currently builds/tests on JDK 25; prefer 17.x only if regressions appear.
- Build uses `sbt-scalajs` (`project/plugins.sbt`, `build.sbt`). Vite integration is implemented locally in `vite.config.mjs` (invokes `fastLinkJSOutput`/`fullLinkJSOutput` and resolves `scalajs:` imports) because the published `@scala-js/vite-plugin-scalajs` output parsing is not sbt-2-friendly here.
- No scalafmt/scalafix/lint config is present; follow existing Scala style and license headers.

## Architecture (high-signal)
- Entry point: `src/main/scala/com/github/oheger/playerserverui/PlayerServerUi.scala` renders `Main.appElement()` into `#app` and triggers initial refresh.
- `Main.scala`: Laminar view/components and DOM wiring; reads state from `UIModel` signals.
- `UIModel.scala`: UI contract (Airstream signals + actions) and shared signal/sort helpers.
- `DefaultUIModel.scala`: production model; loads radio sources and playback state via `RadioService`, tracks current/replacement source, playback, title, source sort mode, and websocket playback state updates.
- `service/RadioService.scala`: STTP `FetchBackend` REST/WebSocket client for Player Server (`/api/radio/*`, websocket `/api/radio/state-changes`), JSON decoding via zio-json.
- `model/RadioModel.scala`: API DTOs + JSON decoders (including websocket `RadioPlaybackStatusUpdate`).
- `DummyUIModel.scala`: static dummy model for UI/layout work without a backend.
- UI shell/assets: `index.html`, `style.css`, `main.js`, `public/`.

## Testing / change quirks
- Tests run in a Scala.js/Node + jsdom environment (not plain JVM-only UI tests); use `sbt test` rather than IDE run configs (`README.adoc`).
- Test DOM setup lives in `test-jsdom-setup.cjs`, loaded as a Node `--require` preload by `Test / jsEnv` in `build.sbt`; it also initializes jQuery from npm. Do not set global `Event`/`MouseEvent` there: Node's WebSocket code requires native `Event`.
- `MainSpec.scala` mounts Laminar elements into a real DOM (`dom.document`) and queries with jquery-facade.
- `DefaultUIModelSpec.scala` uses async ScalaTest + custom signal assertions (`ManualOwner`, eventual signal values); keep signal timing/async behavior in mind when changing model logic.
- For UI-only/layout changes, `npm run dev` with the dummy model path is the intended quick feedback loop; backend-dependent behavior needs the LineDJ Player Server.
