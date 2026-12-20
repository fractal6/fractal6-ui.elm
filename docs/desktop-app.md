# Desktop app: Electron, Tauri, or PWA

Short answer: ship the PWA. It is already implemented in this repo, it needs
no new release pipeline, and the app has no native-only feature that would
justify a desktop wrapper today. This document records the comparison so the
decision can be revisited when a concrete native need appears.

## Starting point in this repo

Facts that constrain the choice:

- The app is an Elm SPA built by webpack into `dist/`. Asset URLs are
  root-absolute (`publicPath: '/'` in `webpack.config.js`), filenames are
  content-hashed in production, and the API URLs (`api.fractale.co` in prod,
  `localhost:8484` in dev) are compile-time constants injected by
  `DefinePlugin`.
- Language is compile-time too: `i18n.py` generates a per-language
  `src/Text.elm` and the `Makefile` builds one output per language
  (`en fr it es`) into separate directories.
- The app always needs the backend (auth, GraphQL, REST, file server). The
  service worker (`docs/service-worker.md`) caches the app shell and hashed
  static assets, and drafts persist in `localStorage`, but there is no
  offline data or local sync.
- Browser APIs in use (`assets/js/`, `public/index.js`): `localStorage`
  (session, drafts, theme, language, menus), clipboard write, file
  input/paste/drop upload (`assets/js/fileCapture.js`), `visualViewport`,
  and D3/SVG rendering for the graph view. No notifications API, no tray,
  no filesystem access, no global shortcuts.
- A "new version" banner (`Components/Navbar.elm`) tells open tabs to
  reload after a deploy, and `forceReload` in `assets/js/ports.js`
  unregisters the service worker and clears its caches.

So a desktop wrapper buys presence (dock/taskbar icon, standalone window),
not capability. The real cost of Electron or Tauri is a permanent
packaging, code-signing, and auto-update pipeline for every OS, architecture,
and language build.

## Comparison

| Criteria | PWA (installable web app) | Electron | Tauri |
|---|---|---|---|
| What ships | The existing `dist/` output, nothing else | App bundle with bundled Chromium + Node.js | App bundle in Rust, renders in the OS webview |
| Download size | 0 extra (assets already served) | Roughly 80-250 MB per installer (one public benchmark: 244 MiB) | Roughly 3-15 MB (one benchmark: 8.6 MiB); Linux AppImage bundles webview libraries and grows much larger |
| Memory | Shared with the user's browser process | One Chromium renderer per window; benchmark idle figures are in the hundreds of MB | Lower; still pays for the system webview process |
| Rendering consistency | Whatever browser the user has (the app is already tested there) | Identical Chromium on every OS | Three engines: WebView2 (Chromium) on Windows, WKWebView (Safari) on macOS, WebKitGTK on Linux |
| Native APIs | Web APIs only (push, share, file picker where Chromium exposes them) | Full Node.js and OS integration | Rust plugins and commands, capability-gated |
| Updates | Automatic on deploy, plus the existing version banner | `electron-builder` + autoUpdater; needs an update feed and signed releases users will accept | Built-in updater pattern; same signing/update-feed needs |
| Offline | Shell + hashed assets cached by the service worker (already done) | Local bundle loads offline, data still needs the backend | Same as Electron |
| Release operations | None beyond the web deploy | Per-OS/arch installers, macOS notarization, Windows signing, per-language builds multiplied | Same matrix as Electron, smaller artifacts |
| Elm integration effort | None, already wired | Small main process, but asset paths and routing need rework (see below) | Small Rust shell, same asset/routing rework plus a Rust toolchain |

Sizes above are orders of magnitude from public benchmarks (single-run
measurements vary a lot); the ranking is stable, the exact numbers are not.

## Electron

Pros:

- Identical Chromium rendering on all platforms, closest to how the app is
  developed and tested today (Chrome). The D3/SVG graph view would behave
  the same everywhere.
- JavaScript-only main process. Existing Elm starters
  (dillonkearns/elm-electron-starter, avh4/elm-desktop-app) and the Medium
  boilerplate series linked in issue #2 cover the basic setup; no new
  language for the team.
- Mature packaging and auto-update ecosystem, and Node.js APIs are there if
  a future feature needs local files, a tray, or global shortcuts.

Cons:

- Largest cost by far: every release is 100 MB-plus per OS/arch to sign,
  notarize, host, and update. Electron major upgrades are a recurring
  dependency chore, and shipping Chromium means owning its security updates.
- Our webpack output assumes an HTTP origin at `/`. Loaded from `file://`,
  root-absolute asset URLs resolve to the filesystem root, and elm-spa v4
  routing parses the page URL, so a local build needs relative paths or a
  custom protocol plus routing adjustments. The alternative - loading the
  deployed site in an Electron window - makes the "app" just a remote
  window: no offline shell benefit, and version skew with the installed
  bundle.
- Loading remote content with Node integration available is the classic
  Electron footgun. It is manageable (context isolation, no `nodeIntegration`,
  strict CSP), but it is a security posture we would have to maintain.
- The per-language build problem multiplies: four languages times three OSes
  times architectures, each needing the full signing treatment.

## Tauri

Pros:

- Small installers (single-digit to low-double-digit MB) and lower memory,
  because it renders in the OS webview instead of bundling Chromium.
- Rust core with an explicit capability/permission model: the frontend gets
  no OS access by default, which is a better default than Electron.
- Built-in updater conventions and signing support; also targets mobile if
  that ever becomes a goal (not a goal today).

Cons:

- Three different web engines. Windows gets WebView2 (Chromium-based, close
  to Chrome), but macOS gets WKWebView and Linux gets WebKitGTK. Web APIs
  the app uses (clipboard write, paste/drop file capture, `visualViewport`,
  fonts, SVG rendering performance for the graph view) can differ on
  WebKit-based engines, and Linux WebKitGTK performance for a D3-heavy page
  is a real risk to verify, not assume away. Windows installs without
  WebView2 need an Evergreen bootstrapper download, which breaks fully
  offline installs.
- A Rust toolchain joins the build (CI included), with slow first builds,
  and no Rust experience in the current Elm/Python/Go contributor mix. The
  Elm-specific examples are forum threads rather than maintained starters.
- Same asset-path, routing, per-language, signing, and auto-update work as
  Electron. The smaller binary saves user disk and download, not maintainer
  pipeline work.

## PWA (installable web app)

Pros:

- Already done. `public/site.webmanifest` declares name, `start_url`,
  `display: standalone`, theme colors, and 192/512 icons;
  `public/index.html` links it and sets `theme-color`; the service worker
  precaches the shell and serves hashed assets cache-first; registration is
  production-only (`public/index.js`). On Chromium desktop browsers
  (Chrome, Edge) and Safari 17 or later on macOS ("Add to Dock"), users get
  an installed app with its own window and dock/taskbar presence.
- Zero new artifacts: the installed app is the deployed web app. Updates land
  on the next deploy, helped by the version banner and the per-commit
  service-worker cache name. No signing, notarization, or update feed.
- The app runs in the browser users already have the session in. On Chrome
  desktop the installed app shares the origin storage (session, drafts,
  theme, language) with the browser tab. Safari's Add to Dock uses separate
  cookies, so users sign in once more there.
- Users without install support simply keep using the website. The fallback
  is the product, not a degraded mode.

Cons:

- Install is browser-dependent. Firefox desktop does not install PWAs from a
  manifest (Windows taskbar web apps arrived in Firefox 143; macOS/Linux
  support was still following), and only Chromium fires
  `beforeinstallprompt` for a custom install button. There is no in-app
  install prompt we can guarantee across browsers, only the browser's own UI.
- No native capabilities beyond web APIs: no tray, no global shortcuts, no
  background work when the app is closed, no filesystem access outside the
  Chromium File System Access API. Push notifications exist for installed
  PWAs in supporting browsers, but the app does not use the Notifications
  API today.
- No app-store listing story out of the box. Stores can wrap PWAs later
  (Trusted Web Activity on Android, packaged submissions elsewhere) if that
  channel ever matters.
- Installability requires HTTPS (or localhost) and a correct manifest.
  Chrome's criteria (MDN): manifest with `name`/`short_name`, icons of 192px
  and 512px, `start_url`, `display`, and `prefer_related_applications`
  absent or false. The manifest previously declared 192x512 icons whose
  files were actually 191x192 and 509x512; the files are now padded to the
  declared sizes and `tests/Js/pwaManifest.test.js` pins that invariant.

## Recommendation

1. Ship the PWA as the desktop path. It is the only option this codebase
   already satisfies, and it matches what the app needs: a backend-connected
   web app with an installable, standalone-window presence.
2. Revisit Tauri (preferred over Electron, for size and the permission
   model) only when a concrete native trigger appears:
   - offline data entry that must sync later (beyond `localStorage` drafts),
   - notifications that must arrive with all browsers closed,
   - local file watching/sync, tray, or global shortcuts,
   - a distribution requirement that web/PWA channels cannot meet.
   Electron becomes the fallback if a Tauri webview (most likely WebKitGTK
   on Linux) blocks a must-have feature and consistent Chromium is required.
3. If a wrapper is ever prototyped, timebox a spike that loads the current
   production `dist/` unmodified on Windows, macOS, and Linux, measures the
   graph view on WebKitGTK, and prices the signing/update pipeline before
   writing feature code. The shell is the easy part in all three options;
   the release pipeline is the project.

## Open PWA items

- Verify install on the deployed HTTPS origin in Chrome and Edge (address-bar
  install icon), and "Add to Dock" in Safari 17+. Local testing needs a
  production build served over HTTPS or localhost; the service worker is not
  registered in dev builds on purpose (see `docs/service-worker.md`).
- Per-language deployments: the Makefile publish step rewrites `/static/` to
  `/<lang>/static/` in `index.html` only, while the manifest link, the
  manifest icon/`start_url` paths, and the service-worker registration in
  `public/index.js` are root-absolute. Confirm how `public-build` is served
  before promising install from `/<lang>/` URLs; relative manifest paths or
  a root deployment would be needed there. The single-origin deployment
  (Go file server at the root) is unaffected.
- Firefox desktop users get the website, not an install prompt. Acceptable
  for now; revisit if Firefox web-app support lands on macOS/Linux.

## References

- Issue #2 resources: avh4/elm-desktop-app, dillonkearns/elm-electron-starter,
  and the Elm Discourse threads on native desktop apps and on Tauri.
- MDN, "Making PWAs installable" and the web app manifest reference.
- Tauri and Electron documentation on architecture, bundle size, signing,
  and auto-update.
- This repo: `docs/service-worker.md`, `public/site.webmanifest`,
  `public/service-worker.js`, `tests/Js/pwaManifest.test.js`.
