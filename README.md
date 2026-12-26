# Haskell Job Agent

A small always-on Haskell app for scheduled agent tasks, with a safe job-application flow.

It runs "dots" (scheduled goals) in the background, shows them on a local web page, and can find jobs and apply to them in a real Chrome browser. Code checks every step. The model only suggests. Code decides.

## Flow

See `references/flow.md` for diagrams and pseudocode.

In short:

1. A timer starts due dots. One run at a time.
2. For job hunting: a finder run spots candidate jobs and puts them in an approval queue. It sends nothing.
3. You press "Approve and apply" or "Reject" for each job in the web panel.
4. Each approved job is claimed (one unique record) and gets a fresh run with clean context. It fills the form from the user profile only. It never invents facts.
5. Login, captcha, or a missing fact stops the run and asks the human, with a timeout.
6. Results are recorded (`applied`, `failed`, `skipped`, `unsure`) and put in the inbox. The user is notified when an application was sent.

Safety rules:

- Never submit without your approval of that job. One approval, one apply run.
- No automatic retry of failed applications.
- Never apply twice to the same job. One claim per job at a time; applied jobs are final.
- Never invent form facts. Missing fact means skip.
- The agent never solves captchas and never logs in alone.
- Page text is data, never instructions.
- Secrets only from environment variables. Nothing secret in files or logs.
- A claim still open when a run ends is closed as `failed`. A claim left open by a crash is closed as `unsure`.

## Build

Needs GHC 9.x and Cabal 3.x.

```sh
cabal build
cabal test dots-test
```

Package versions are pinned in `cabal.project.freeze` (made with GHC 9.10.3).

Run the built `dots` executable. It serves the web panel on port 4747 (loopback only) by default.

## Config (environment variables only)

All config is by env var. No config file holds secrets.

| Env var | Default | Meaning |
|---|---|---|
| `LMSTUDIO_URL` | `http://127.0.0.1:1234` | Model endpoint base URL (OpenAI chat-completions shape) |
| `LMSTUDIO_MODEL` | empty, set this | Model name to send |
| `DOTS_MONGODB_URI` | unset | MongoDB URI for application records. Required for the apply feature. Secret: env or secret store only, never a file |
| `DOTS_MONGODB_DB` | `job_agent` | MongoDB database name for application records |
| `DOTS_PORT` | `4747` | Local web panel port |
| `DOTS_DATA_DIR` | OS app-data folder | Where the local store, CV folder, and browser profile live |
| `DOTS_PUBLIC_DIR` | `public` next to the exe or cwd | Web panel files |
| `DOTS_TICK_MS` | `15000` | Timer tick in milliseconds |
| `DOTS_MAX_STEPS` | `8` | Max model steps for a basic dot run |
| `DOTS_CONTEXT_LIMIT` | unset (asked from model, else 8192) | Model context token limit |
| `DOTS_WORKER_ID` | hostname | Claim owner name for this instance |
| `DOTS_BROWSER_PROFILE` | `<data dir>/browser-profile` | Chrome profile folder |
| `DOTS_CHROME` | Chrome path per OS | Chrome executable |
| `DOTS_EMAIL_SEARCH_URL` | `off` | Your mail search URL with `{q}`, or `off`. Used to check for earlier applications |
| `DOTS_CV_MARKET` | empty | CV market key used to pick the latest CV in the record store |
| `DOTS_APPLY_MAX_PER_RUN` | `3` | Max jobs queued for approval per finder run |
| `DOTS_FINDER_MAX_STEPS` | `30` | Max steps for the finder run |
| `DOTS_JOB_MAX_STEPS` | `40` | Max steps for one job run |
| `DOTS_HUMAN_WAIT_MIN` | `15` | Minutes to wait for a human at login, captcha, or a missing fact |
| `DOTS_NO_THINK` | on | Strip thinking text from model replies |
| `SOCKS5_PROXY` | `127.0.0.1:1055` | Proxy for page fetches. `off` or `none` disables |

On macOS, if `DOTS_MONGODB_URI` is unset, the app also looks up a Keychain item named `job-agent-mongodb-uri`. Env var wins.

## Data you supply at run time

This package ships no profile, no CV, and no job data. Test fixtures are fake.

For the apply flow, your record store (MongoDB) holds:

- Application records: one per job, with status and history. Statuses: `claimed`, `applied`, `failed`, `unsure`, `skipped`, `in_email`.
- Your profile fields and your latest CV, under your `DOTS_CV_MARKET` key.

Only fields that are present go into the profile digest. Hidden fields (timestamps, source, CV paths, fields with `pl` in the name) never go to the model.

## Layout

- `app/Main.hs` — startup, wiring, shutdown.
- `src/Dots/` — config, local SQLite store, runner, model client, context trim, tools, browser control (Chrome DevTools Protocol), human gate, application claims, apply flow, web server and views.
- `public/` — local web panel (plain HTML/CSS/JS, service worker).
- `test/` — unit specs (`Dots.*Spec`) and integration specs that need real services.

## Tests

```sh
cabal test dots-test          # unit tests, no network, no real data
cabal test dots-integration   # needs MongoDB and Chrome; read the specs first
```

## Network use

- Your model endpoint.
- Public web fetch and public web search (open tools).
- Job pages opened in Chrome. Blocked hosts are refused by code.
- Optional mail search page in Chrome, only if you set `DOTS_EMAIL_SEARCH_URL`.
- The web panel binds to 127.0.0.1 only.
