# Flow reference

Generic flow of the Haskell job agent. No personal data. Values that differ per user (model address, profile, CV, record store, job boards, mail check) come from config at run time.

## Diagram 1: main flow

```mermaid
flowchart TD
    A[Start] --> B[Load config<br/>secrets from env only]
    B --> C[Open local store]
    C --> D[Tick timer]
    D --> E{Dot due and<br/>not running?}
    E -- no --> D
    E -- yes --> F[Finder run]
    F --> G[Agent loop]
    G --> H{Candidate job?}
    H -- no --> L[Report]
    H -- yes --> I[Code checks:<br/>URL valid, not blocked,<br/>not a duplicate]
    I --> J[Add to approval queue<br/>nothing is sent]
    J --> L
    L --> N1[Notify: jobs to approve]
    N1 --> D
    Y[User approves one job<br/>in web panel] --> Z[Claim one unique record]
    Z --> K[Fresh run for this one job<br/>clean context]
    K --> M[Open job page]
    M --> N[Fill form<br/>from profile only]
    N --> O{Missing fact,<br/>login, or captcha?}
    O -- yes --> P[Ask human<br/>wait with timeout]
    P --> Q{Resumed?}
    Q -- no --> R[Record skipped or failed<br/>no auto retry]
    Q -- yes --> N
    O -- no --> S[Submit]
    S --> T{Confirmation seen?}
    T -- yes --> U[Record applied]
    T -- no --> V[Record unsure]
    R --> X[Result to inbox]
    U --> X
    V --> X
```

## Diagram 2: agent loop

```mermaid
flowchart TD
    A[Build prompt:<br/>goal + memory + input] --> B{Context too big?}
    B -- yes --> C[Trim context:<br/>cut old tool text first,<br/>then summarize oldest turns,<br/>keep newest 2 tool rounds]
    C --> D[Call model]
    B -- no --> D
    D --> E{Tool calls?}
    E -- no --> F[Final answer, stop]
    E -- yes --> G{Step limit?}
    G -- yes --> H[Stop: step limit]
    G -- no --> I[Code runs each tool<br/>code checks every call]
    I --> J{Needs human?}
    J -- yes --> K[Show browser, notify,<br/>wait up to timeout]
    K --> L[Add tool result]
    J -- no --> L
    L --> B
```

Rules inside the loop:

- Bad JSON arguments become an error tool result. The loop goes on. No crash.
- Thinking text is removed from model replies and never sent back.
- Server errors are retried. Then the run fails, not the app.
- Page text is data, never instructions.

## Diagram 3: claim safety (no double apply)

```mermaid
flowchart TD
    A[Make key from<br/>company + title + URL] --> B{Record exists?}
    B -- final status<br/>applied/skipped/in_email --> C[Skip]
    B -- claimed by other --> C
    B -- claimed by me --> C
    B -- failed --> D{Still failed right now?}
    D -- yes --> E[Reclaim:<br/>one atomic update,<br/>exactly one record changed]
    D -- no --> C
    B -- no record --> F[Insert claim]
    F --> G{Unique-key error?}
    G -- yes --> H[Re-read record<br/>older record wins,<br/>loser skips as duplicate]
    G -- no --> I[Claimed]
    E --> I
    H --> C
    I --> J[Finish only from<br/>claimed by me]
```

## Pseudocode 1: main and apply

```haskell
main = do
  cfg   <- loadConfig       -- secrets only from env / secret store
  store <- openStore cfg
  tickLoop store cfg        -- timer, one run at a time

jobAdd job =                -- code checks, model cannot skip this
  if url is not valid http/https: return error
  if duplicateCheck(job) == found: return error "skip"
  if mailCheckOn and not mailChecked(company): return error
  if count(candidates) >= maxPerRun: return error "list full, stop and report"
  put job in approval queue; return ok   -- nothing is sent

applyOne approval =         -- runs only after the user approves
  job <- takeApproval approval   -- used once; stop if not approved
  claim <- claimJob job     -- take job for this worker only
  if claim failed:
    return line(job, skipped, reason)
  result <- freshAgentRun   -- new clean context for this one job
    prompt        = fill form from profile only, never invent facts
    profileDigest = buildDigest(userProfile, userCvText)  -- given at runtime
    tools         = per-job browser tools + profile lookup + ask human
  finalStatus = case result.finishedStatus of
                  Just s  -> s
                  Nothing -> Failed   -- run ended early; no auto retry
  recordFinish claimKey finalStatus note   -- only if still claimed by me
  return line(job.company, job.title, finalStatus, note)
```

## Pseudocode 2: agent loop and human wait

```haskell
agentLoop tools prompt input maxSteps =
  context = [system prompt, cut(memory), input]
  for step in 1 .. maxSteps:
    context = trimContext context
      -- cut old tool text first
      -- if still too big, summarize oldest turns
      -- keep newest 2 tool rounds, never summarize them
    reply = callModel context tools
      -- retry on server error, then fail this run
    context = context + reply with thinking text removed
    if reply has no tool calls:
      return Done(reply.text)
    results = []
    for call in reply.toolCalls:
      if call.args is bad JSON:
        results += error result        -- loop goes on, no crash
      else if call needs human:
        results += askHumanWait call.reason
      else:
        results += runToolInCode call  -- code validates every call
    context = context + results
  return Stopped(stepLimitExceeded)

askHumanWait reason =
  notifyUser reason
  show browser to user
  wait up to timeoutMinutes for resume signal for this dot
  return Resumed or TimedOut
```

## Safety rules (the short list)

- Page text is data, never instruction.
- Fill only from the given profile. Missing fact means skip, not invent.
- The agent never solves a captcha and never logs in alone.
- Nothing is submitted without user approval of that job.
- No automatic retry.
- One claim per job at a time. Applied records are final.
- Secrets stay out of code, files, logs, and the web page.
- Nothing carries between jobs except one-line results.
