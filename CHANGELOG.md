# Changelog

## Unreleased

## 0.10.0 — 2026-12-11

This release adds top-level HTTP dispatch for handlers that block, an
opt-in host journal of invocation records, `:around` wrappers and
success exit codes, a shared batch policy, and verified installed
resources.  A standalone server now outlives a client that disconnects
mid-reply.  Every seeding adapter now admits only declared input names,
HTTP reads a JSON body as UTF-8, and the batch launcher hands handlers
UTF-8 text under any locale.  Emacs 29.1 remains the minimum.  Clime
0.10.0 is the last release that supports Emacs 29; 0.11.0 will require
Emacs 30.1 or later.

### Breaking changes

- **HTTP rejects undeclared and ineligible input names.** A query, form or
  JSON parameter name gets HTTP 400 after route and HTTP policy checks unless
  it is declared for the resolved command and eligible on the request
  surface; a CLI-only inline option that was accepted before is now
  rejected. Names are resolved without interning request input.
- **Query and form credentials must be configured.** Existing query/form
  AUTH credentials need the server configuration
  `:consumed-params '("token")`, or a move to real credential headers
  (recommended: Authorization or X-Token). Configured exact names are
  reserved on that server's query/form surface and removed before command
  inputs, even on commands declaring those names. Consumption leaves JSON
  members, nested data, path arguments and real headers alone, and it does
  not exempt source policy: a consumed query on a JSON-body-only route
  still gets 400.
- **Pipe and spool reject undeclared top-level input names** with status
  400, as HTTP does. All seeding adapters use one admission boundary after
  route and adapter policy checks, before values are seeded. Names resolve
  exactly against the nearest eligible declaration, including prepared
  aliases and inline owners. The error reason is `unknown-parameter`, with a
  constant message.
- **A JSON request body must be valid UTF-8.** HTTP serve decodes the body
  as UTF-8 before parsing it, so a literal non-ASCII string such as
  `"café"` reaches the handler as the same text as its escaped form
  `"caf\u00e9"`; before, the literal arrived as raw octets. A body that is
  not valid UTF-8 is now a malformed JSON body. The request's raw body and
  its byte count are unchanged.
- **Launcher text values must be valid UTF-8.** A launcher run under
  `LC_ALL=C` now hands handlers the same text as under a UTF-8 locale:
  `clime-run-batch` decodes non-ASCII parameter values of text types as
  strict UTF-8. Before, such a value arrived as raw bytes, so `"café"` was
  5 bytes and character functions corrupted it. A value that is not valid
  UTF-8 (including overlong forms, surrogates and code points above
  U+10FFFF) is now a usage error, exit 2. `file`, `directory` and `path`
  values and custom types with `:argv-encoding 'opaque` keep their exact
  bytes; each `choice` branch applies its own rule. Command and flag
  names, stdin, environment, config, defaults and direct `clime-run` calls
  are unchanged, and the invocation event keeps the original argv.
- **Install declarations are literal paths.** Every `MODULES` and
  `RESOURCES` entry must be a relative path of printable ASCII without
  whitespace or `*`, `?`, `[`, `]`, and without empty, `.` or `..`
  components; anything else is refused with `reason=invalid-path` before
  staging. A glob in `MODULES`, `LIB_DIRS`, `RESOURCES` or `INSTALL_SMOKE`
  stays a literal name instead of being expanded by the shell. A declared
  source reached through a symlink, or one that is not a regular file, is
  refused with `reason=unsafe-path`.

#### Migrating

- To accept extensible data over HTTP, pipe or spool, declare a payload
  parameter and put dynamic keys inside its value.
- Replace query/form credential parameters with an Authorization or
  X-Token header, or name them in `:consumed-params`.
- Expand install globs in Make, for example with `$(wildcard ...)`, which
  still runs before the installer.

### Added

- **Top-level HTTP dispatch**: a route can run from the top level instead
  of the network filter. Set `:dispatch top-level` and a `:bound` in seconds
  in its HTTP adapter policy; a group's `:dispatch` applies to its commands
  unless they override it, and the effective `:bound` is the smallest one
  set along the path. Such a request is checked inline (auth, URL, HTTP
  policy, at most 8 queued) and then waits in a queue; call
  `clime-serve-loop` (or `clime-serve-run-pending`) from the top level to
  run it. Its handler may block, for example on a Futur, while other routes
  keep being answered. A queued request past its deadline gets 504, a full
  queue gets 503, and a client that closes first is recorded as 499.
  Handlers read their deadline with `clime-serve-request-deadline` and
  `clime-serve-request-remaining`, and `clime-serve-request-on-close`
  registers a callback for an early close. Routes without the key run
  inline exactly as before.
- **Host invocation journal**: a host can collect the full invocation
  record of every Clime app by creating the owner-private directory
  `${XDG_STATE_HOME:-~/.local/state}/clime/invocations`. Each finalized
  invocation then appends one unredacted record to `events.jsonl` there,
  after the app's own `:on-invocation` hooks; a hook can withhold its event
  with `inhibit-host-log`. Without the directory nothing changes. An unsafe
  destination (symlink, wrong type or owner, not private) is refused with
  one stderr line and never repaired; output and exit status are
  unaffected.
- **`:around` and success exit codes**: apps can declare `:around`, a
  wrapper of one thunk around a CLI run's parse, dispatch and terminal
  events, and handlers can call `clime-run-set-exit-code` for a
  success-only exit status. The terminal lifecycle event carries the final
  code, after handler output and before `clime-run` returns.
- **Shared batch hygiene**: `clime-make init --batch-hygiene` (and
  `INSTALL_PRE_EVAL` with `clime-batch-hygiene`) applies one short-lived
  batch policy before the app loads: TERM uses the signal's default action,
  Org element cache persistence is off, and only `org-persist-write-all`
  and `org-persist-gc` leave `kill-emacs-hook` (Org's own temp-dir cleanup
  stays). Services declared with `--batch-hygiene-spec` keep Emacs's
  defaults from startup. `--batch-hygiene` with `--standalone` is a usage
  error.
- **`INSTALL_PRE_EVAL`**: an application declares one optional Emacs Lisp
  form, before `include lib/clime/mk/install.mk`, that runs once in the
  destination compiler before any declared file is compiled and once per
  run of the installed launcher before the application feature is
  required. Anything but exactly one form on one line is refused with
  `reason=invalid-pre-eval` before a directory is created.
- **Verified installed resources**: the installer writes a
  `clime-install-v2` manifest with a content digest for every installed
  file, a resource digest for every declared resource, the source revision,
  tree and dependency owners, and the observed compiler. After smoke it
  re-verifies the declared resources and the full inventory; a failure
  keeps the previously published runtime, manifest and launcher.
  `clime-install-resource-read` from the new `clime-install-manifest`
  module returns a declared resource only after checking it against that
  inventory.
- **Response contracts in Agent Skill exports**: exports describe the
  default buffered `ok/data/error` contract only when the selected format
  uses it. A custom finalizer, error handler or streaming format can declare
  `:response-contract`, a static plist of `:summary`, `:success-example` and
  `:failure-example` strings, to document its own contract; this changes
  documentation, not output.

### Changed

- **Typed error details are kept whole.** The default envelope preserves
  complete JSON-encodable typed error details; 0.9.0 replaced details over
  4096 encoded UTF-8 bytes with a bounded marker, which could discard
  recovery receipts and verdict reports. Absent details and the
  unencodable-data fallback are unchanged.
- **Typed conformer errors are kept.** A native typed command error from an
  option or argument conformer is re-signalled as itself before node and
  required checks, instead of being folded into usage validation. Ordinary
  validation failures keep the existing usage aggregation.
- **JSON body values are seeded as decoded.** A JSON body member keeps its
  decoded value: `""` stays the empty string and `null` (or `{}`) seeds a
  present `nil`. The bare-flag shorthand that turns an empty value into `t`
  now applies only to the query string and form fields.

### Fixed

- **A client that disconnects mid-reply no longer stops a standalone
  server.** Generated and installed launchers ignore SIGPIPE before they
  start Emacs (launcher format v5); processes that Emacs starts keep the
  default. An HTTP reply to a closed connection is dropped with one log
  line instead of escaping the network filter. A host that starts
  `emacs --batch` directly must ignore SIGPIPE itself.
- **Repeated empty vectors are wire data.** Repeated empty plain vectors
  are accepted as wire-data leaves; Emacs shares their identity and they
  cannot contain cycles. Nonempty sharing and forbidden values remain
  rejected.
- **`make install` under an abbreviated home directory**: recording the
  source no longer refuses a batch Emacs whose working directory is
  abbreviated to `~/...`.
- **`clime-reload` reloads `clime-batch-hygiene` and
  `clime-install-manifest`** when they are loaded.

### Known limitations

- **Pipe and spool decoding is unchanged.** Admission rejects undeclared
  names, but the pipe/spool decoder and its symbol interning are as in
  0.9.0.
- **Body form values are outside the URL text guarantee.** Values from
  `application/x-www-form-urlencoded` and `multipart/form-data` bodies keep
  `web-server`'s decoding: `+` becomes a space, then one percent-decode,
  with no UTF-8 check. Multipart parts reach handlers unchanged.
- **The single-file bundle and `package-vc` do not include the
  `web-server` fork.** As in 0.9.0, install the fork at
  `6f962b8a466d62c057d5e52e302d3186e0042f71` as well, or pass `-L` to a
  checkout of it.
- **`clime-make serve` does not run top-level dispatch.** Its top-level
  routes answer 504 once their bound passes; start the server from your
  own script with `clime-serve-loop` instead.
- **Request framing timeouts are lazy**, as in 0.9.0: a quiet incomplete
  connection is reclaimed when later input or a later connection checks
  its deadline, and new connections are refused while 16 are held.

## 0.9.0 — 2026-11-08

This release makes `{ok,data,error}` the default JSON output, adds typed
command results, owned-prefix installation and an opt-in launcher
timeout, and hardens the local RPC wire format.  The HTTP server now
frames complete request bodies and decodes URL text once as UTF-8.  It
also contains the help, menu, Agent Skill and local RPC fixes prepared
for 0.8.1, which was not published; there is no 0.8.1 release.

### Breaking changes

- **Default buffered JSON is `{ok,data,error}`.** Success has
  `error:null`; failure has `data:null` and `error.reason`, `message`, and
  non-nil optional `details`. There is no `success` alias or `error.code`;
  process exit status remains separate. Emitted items always form an array
  under `data` and override the handler return value. Empty success emits
  `data:null`; empty listings use an explicit empty array. Envelope-shaped
  return values are nested as ordinary data. Details over 4096 encoded UTF-8
  bytes are replaced by a bounded marker.
- **Default JSON control/error paths emit one envelope.** Usage
  hints go to stderr, and `--json --help` / `--json --version` put their text
  in `data`. Shared HTTP command/introspection and JSON pipe/spool handler
  bodies inherit this change. Transport framing/status, adapter-owned error
  projections, custom callbacks/finalizers, explicit output bypasses and
  opt-in streaming keep their own contracts; MCP protocol output is unchanged.
- **Wire data is plain data.** The dispatch port and the pipe and spool
  transports accept only plain data (see *Changed*). A request that
  previously carried a record, a hash-table with a custom test, a string
  with text properties, or shared list structure is now rejected with a
  structured 400 instead of reaching the handler.
- **Root `--timeout` is reserved.** Root options named `--timeout`,
  including aliases and inline-promoted options, are reserved for the
  generated launcher. Subcommand options with that name retain their
  meaning. Launcher refusals before Emacs starts emit no invocation or
  lifecycle events.
- **`clime-serve` needs the `cosmicz/emacs-web-server` fork.** Starting a
  server now requires `ws-request-raw-query` and `ws-request-form-params`,
  provided by the release's pinned fork commit `6f962b8a`. Upstream `web-server`
  (eschulte, or the MELPA package) lacks them, and a server refuses to start
  with an error naming the missing accessor, also when that `web-server` was
  loaded before Clime. Start a fresh Emacs process after installing the fork;
  changing `load-path` does not replace an already loaded package. A source
  checkout gets the fork with
  `make submodules`, and `make install` ships it. See *Known limitations*
  for the single-file bundle and `package-vc`.

#### Migrating to the JSON envelope

- Test `ok` for success and read the failure kind from `error.reason`;
  `success` and `error.code` are gone. Exit statuses are unchanged.
- Read results from `data`. Emitted items are always an array there and
  replace the handler's return value; an empty success is `data:null`.
- `--json --help` and `--json --version` return their text in `data`, and
  usage hints for JSON errors go to stderr.
- A custom `:finalize` on an output format owns its output and is not
  wrapped, so an app that needs another shape can declare its own format.

### Added

- **Typed command results**: a handler can signal `clime-not-found`,
  `clime-rejected`, `clime-indeterminate` or `clime-usage-error` with a
  stable `:reason` and plain-data `:details`, or return `clime-result` to
  report a partial outcome together with a value. The CLI exit code, the
  HTTP status and the `clime-invoke` return are all derived from that one
  result, so two failures that share CLI exit 1 can answer HTTP 404 and
  500. Existing handlers retain their exit codes and HTTP statuses; default
  JSON output follows the envelope described above.
  The programmatic `clime-invoke` return gains `:result`, `:outcome`,
  `:value`, `:value-p` and `:error`. A finalizer with a fixed fourth
  parameter also receives the result; three-argument finalizers are called
  as before.
- **Category headings in `clime-invoke`**: the interactive menu groups child
  commands under their `:category` headings, including categories inherited
  from inline groups, using exactly the grouping and order of CLI `--help`.
  Uncategorized commands stay under "Commands"; key assignments and
  selection are unchanged, and a menu without categories renders as before.
- **Owned-prefix Clime CLI installation**: `make install`, `verify-install`
  and `uninstall` use Clime's shared installer, defaulting to `$HOME/.local`.
  The installed closure includes HTTP serving and Skill export dependencies.
  Apps generated by installed `init`/`quickstart` depend on that prefix;
  uninstall removes the entire owned runtime after ownership checks.
  Applications that vendor Clime can include `mk/install.mk` to get the
  same three targets for their own declared runtime.
- **Opt-in batch launcher timeout**: regenerated source and installed
  launchers accept leading `--timeout SECONDS` or `--timeout=SECONDS`.
  GNU coreutils timeout bounds Emacs startup through output, with a
  five-second TERM-to-KILL grace. Ordinary expiry returns 124; forced
  SIGKILL remains 137. Missing GNU timeout refuses before app load.
  Durations above 31536000 seconds refuse before probing the tool, avoiding
  native timer overflow that could otherwise run a command without a bound.
  Omitted bounds preserve direct execution. Partial output and committed
  effects can remain after timeout; no rollback or retry is performed.
  The bound applies to the Emacs invocation; descendant cleanup is not
  guaranteed.

### Changed

- **Wire data is plain data**: one iterative validator now guards every data
  field of the dispatch port (input values and metadata, request metadata
  and auth context, response metadata and adapter data), and `clime-pipe` and
  `clime-spool` delegate to it. Accepted: conses, vectors, hash-tables using
  `eq`, `eql` or `equal`, numbers, strings without text properties,
  non-callable symbols and bool-vectors, as a tree. Rejected: callables
  anywhere (including hash-table keys and values), records, char-tables,
  propertized strings, live objects, custom-test hash-tables, and shared or
  circular structure. Dispatch requests revalidate every input record rather
  than trusting its type.
- **Pipe and spool frames are decoded without the Lisp reader**: a bounded
  parser reads each frame and builds hash-tables only with `eq`, `eql` or
  `equal`, so a frame naming another hash-table test no longer runs that
  test's code before validation. Frames are bounded by
  `clime-pipe-frame-limits` and `clime-spool-frame-limits` (16 MiB, depth
  10000, one million nodes); a frame past them is a 400 client fault. A
  pipe line cut at the bound is refused once and the next frame is served.
  Symbols whose names contain a line feed or carriage return are refused
  in both directions, so no frame holds a raw line break.
- **Local RPC faults are classified**: a pipe or spool frame that cannot
  become a request is answered with one 400 and the transport keeps
  serving; an internal fault is a 500. Help, version and no-handler frames
  still report `completed`.
- **Spool responses are correlated by the request filename**: the spool
  worker answers a claimed request only under its own filename id. A frame
  whose `:id` differs is rejected before dispatch, and an unreadable frame
  can no longer direct its error response to another request's slot.
- **Vendored `web-server` source**: the `lib/web-server` submodule now
  tracks `cosmicz/emacs-web-server`, a fork of Eric Schulte's web-server,
  pinned at `6f962b8a`. In an existing checkout, run `git submodule sync`
  and then `git submodule update --init` once.
- **HTTP URL text is decoded once as UTF-8**: the request path and query
  are split on their raw `/`, `&` and `=` before percent-decoding, so an
  encoded delimiter stays inside its value or segment, and each value is
  decoded exactly once (`%2526` is `%26`). Non-ASCII query keys, values and
  path segments reach handlers as text; raw non-ASCII octets are checked the
  same way. In the query `+` is a space and `%2B` is `+`; in a path `+` stays
  literal. Empty query fields (`&&`) no longer produce an input. A malformed
  escape or invalid UTF-8 gets a 400 `clime-serve-malformed-url` after
  authentication and before dispatch. Authentication predicates keep the raw
  `:path`, so exact raw allowlists work as before, and also receive
  `:segments`, the decoded path that routing uses, and `:url-error`.
- **HTTP request bodies are framed before dispatch**: the server reads a
  complete, byte-counted body before decoding, authentication or the
  handler, so a body that arrives in several TCP writes is no longer cut
  short. Framing is bounded by default to 8 MiB per body, 64 KiB per header
  block, a 30-second framing interval and 16 incomplete connections.
  Framing refusals (400, 408, 413, 431, 501) reach neither authentication
  nor the application. For authorized requests, malformed JSON over the
  body limit gets 413 and malformed JSON within it gets 400; a disallowed
  method gets 405 with `Allow`. README *Request framing limits* states the
  limits and their exposure before authentication.
- **README**: the introduction now covers all four invocation surfaces and
  opens with an overview of surfaces, projections, telemetry and the MCP
  engine, with each limitation stated.

### Fixed

- **HTTP route policies read the real request headers**: the Origin,
  Sec-Fetch-Site and Content-Type that the `:same-origin` and
  `:content-types` adapter policies check now come only from the request's
  HTTP headers, matched in any letter case. Before, the real headers were
  missed and a query parameter of the same name was read instead, so
  `:same-origin` could allow a cross-site browser request and
  `:content-types` could refuse a correct JSON request. A query parameter
  with one of these names is still an ordinary query input.
- **The `init --client` wrapper runs under bash 3.2**: the generated
  emacsclient wrapper runs with `set -u`, and bash before 4.4 (including
  the macOS `/bin/bash` 3.2) treats an empty array as unbound there, so the
  wrapper aborted when called with no arguments or with no connection
  options.
- **Help usage omits inline groups**: `Usage:` lines no longer print inline
  group names, which the parser never requires. This covers `--help` before
  or after the command, `--help` after a rest argument, nested inline groups,
  help on an inline group itself, and aliases whose target is spelled
  through an inline group. Non-inline groups (hidden or not) keep their
  name; category headings in the help body are unchanged.
- **Agent Skill export shows `--no-X` spellings**: negatable options render
  as `--flag / --no-flag`, so agents can discover how to turn off an option
  that defaults to on (for example `clime-make`'s `--auto-paths`).
- **Agent Skill export and HTTP introspection include `clime-mutex` and
  `clime-zip` options**: options declared in a command's inline conformer
  groups were missing from `SKILL.md` and from `/_api/commands`. They are
  now projected (hidden and alias-locked members stay out), and `SKILL.md`
  states the constraint as "Mutually exclusive" or "Use together".
- **Long and deeply nested plain data is accepted**: the previous recursive
  wire check rejected plain lists longer than Emacs' evaluation depth.
- **`clime-make serve` finds the vendored `web-server`**: a built
  `clime-make` resolved `lib/web-server/` from its own script path instead
  of `clime-serve`'s, so serving failed with "Cannot open load file:
  web-server" unless `-L` was given. The path is now taken from where
  `clime-serve` was loaded. When `web-server` cannot be found, the error
  says to run `make submodules` or pass `-L`. Loading the single-file
  distribution as a library no longer fails before looking for it.
- **The `init --client` wrapper passes piped input under bash 3.2**: it
  captured standard input only when `read -t 0` reported pending data,
  which the macOS `/bin/bash` 3.2 never does for a pipe and which could
  miss a slow writer on any bash. It now reads standard input to EOF when
  standard input is not a terminal and an argument is `-` or `--NAME=-`.
- **Installed launchers keep to the installed bytecode**: an `.eln` that an
  interactive Emacs had compiled from the installed runtime into the user's
  eln-cache could replace the installed `.elc` and run stale code. The
  launcher now sets `load-no-native` before its first load path. README
  states what this does not cover.
- **A failed connection accept is logged, not signalled**: the server's
  logger raised `wrong-type-argument` when Emacs reported an accept failure
  with no client. It now writes one line with nil host and port.
- **Dispatched HTTP connections release retained request state** on peer
  close and server stop, including keep-alive and WebSocket handoffs.
- **`clime-reload` reloads `clime-skill`** when it is loaded.
- **Example**: the `pkm` runner option reads `PKM_RUNNER`, as its help says.

### Known limitations

- **Body form values are outside the URL text guarantee.** Values from
  `application/x-www-form-urlencoded` and `multipart/form-data` bodies keep
  `web-server`'s decoding: `+` becomes a space, then one percent-decode,
  with no UTF-8 check. Multipart parts reach handlers unchanged. They still
  carry the `query` source tag.
- **The single-file bundle and `package-vc` do not include the
  `web-server` fork.** `dist/clime.el` does not bundle `web-server`, and
  `package-vc-install` does not fetch submodules. To serve over HTTP from
  either, install the fork as well, for example with
  `(package-vc-install "https://github.com/cosmicz/emacs-web-server"
  "6f962b8a466d62c057d5e52e302d3186e0042f71")`, or
  pass `-L` to a checkout of it. The startup error still suggests
  `make submodules`, which only fits a source checkout.
- **Request framing timeouts are lazy.** A quiet incomplete connection is
  not closed at 30 seconds by a timer; it is reclaimed when later input or
  a later connection checks its deadline. While 16 incomplete connections
  are held, new connections are refused.

## 0.8.0 — 2026-09-09

This release adds command-surface policy, local RPC transports, Agent Skill
export, an MCP tools engine, and correlated invocation telemetry.

**Migration:** replace `:after-execute (CTX EXIT DURATION)` with
`:on-invocation (EVENT)`. For handler-only logging, filter on
`clime-invocation-event-handler-invoked-p`; use the event's context, exit code,
and execution duration. `:on-lifecycle` is the separate opt-in hook for paired
start and terminal events.

### Added

- **Surface-aware command contract policy**: `clime-contract-nodes`,
  `clime-contract-find`, and `clime-contract-effective-options` expose
  policy-filtered live declarations under mandatory `:surface`, `:tree-mode`,
  `:visibility`, and `:value-mode` inputs. HTTP `/_api/commands` and
  `/_routes` plus Agent Skill export use this shared traversal; static-safe
  formatters never execute handlers or dynamic declaration values.

- **Per-surface command availability**: `:surfaces` on apps, groups, and
  commands restricts discovery and execution across `cli`, `invoke`, `serve`,
  and `mcp`. Omitted declarations preserve the established CLI, interactive,
  and serve behavior; MCP command leaves are default-closed while neutral app
  and group containers remain pass-through for explicitly MCP-enabled
  descendants. Declarations narrow by ancestor intersection, denied names
  cannot fall through to positional routing, and the injected `/_routes` and
  `/_api` nodes are explicitly serve-only.

- **Transport-neutral MCP 2025-11-25 tools engine**: the optional
  `clime-mcp` module provides per-session initialization, version and
  capability negotiation, ping, `tools/list`, and `tools/call` handling over
  decoded JSON-RPC objects. Tool discovery and invocation are explicit ports;
  transports, command projection, policy, and Emacs introspection remain
  separate. The V0 engine advertises only tools and deliberately omits tasks,
  cancellation, prompts, resources, and server-initiated requests.

- **Local invocation telemetry sinks**: the optional `clime-telemetry` module
  keeps its privacy-safe metadata-only JSONL API and adds opt-in, result-aware
  JSONL and readable ELD hook constructors. The fixed sensitive record stores
  direct-user params, handler return presence/value, exit code, structured
  error, and final HTTP status without capturing stdout or response bodies.
  Unsupported values receive field-level tagged fallbacks; appenders write
  UTF-8, retry transient locks, create parents, and protect new files as 0600.

- **`clime-make skill` — export an app as a portable Agent Skill**: a new
  subcommand that projects a `clime-app`'s command contract into a
  provider-neutral [Agent Skills](https://code.claude.com/docs/en/skills)
  package headed by `SKILL.md`. One generated skill is semantically
  identical for Claude Code and Codex; `--target portable|codex|claude`
  selects only the install layout (`<base>/.claude/skills/NAME/`,
  `<base>/.agents/skills/NAME/`, or a standalone directory). Reuses the
  `serve` app-loading contract (`--app`, `-L`, `--auto-paths`); `--command`
  sets the executable spelling agents invoke. Generation is deterministic
  (byte-identical output), atomic (temp-dir + rename; no partial directory
  on failure), and fails closed on an existing destination unless
  `--force`. New `clime-skill.el` module (`clime-skill-manifest` /
  `clime-skill-render` / `clime-skill-write` / `clime-skill-export`).
- **Skill export never leaks runtime state**: only static declaration
  metadata is serialized. Handlers, `:setup`, `:config`, and dotenv are
  never executed; env vars are documented by name only (never read);
  function-valued `:default`/`:choices` are never resolved; opaque
  defaults are redacted. The app file is still *loaded* (top-level Elisp
  runs), so `skill` requires a trusted input file — documented explicitly.
- **Agent Skills conformance and exact invocation grammar**: `name` is
  clamped to the spec's 1–64 char token bound; `description` is
  non-empty, ≤1024 chars, with a trigger-capable fallback when the app
  has no help; YAML scalars that would retype (`true`, `123`, …) are
  quoted so `name`/`description` stay strings. The rendered guide shows
  fixed-arity `nargs=N` as N placeholders, documents `:count` as an
  accumulating repeatable, renders root arguments/examples, and states
  the option-scope rule (root options global until `--`; a group's or
  command's options apply once its name appears). A `:multiple` option
  documents both repeated (`--opt x --opt y`) and space-separated
  (`--opt a b c`) values. `--command` is validated against a strict
  executable-token grammar; shell/Markdown metacharacters are rejected.
  The generated `name` always equals its destination directory basename
  (Agent Skills conformance): the portable `--output` basename must be a
  valid skill name and sets `name`; codex/claude derive both from the
  app name. Forced replacement (`--force`) is rollback-safe even under
  compound failure: the previous skill is moved aside, restored if the
  install fails, and *preserved* (with its recovery path reported) if
  the restore also fails — a failed replace never destroys a valid skill.

- **Transport-neutral dispatch and local RPC transports**: `clime-dispatch`
  defines input, request, and response ports that separate command dispatch
  from its transport. `clime-pipe` accepts a framed request on standard input
  for process-pipe callers, while `clime-spool` provides a file-spool RPC
  transport for sandboxed clients; both preserve normal parsing, output, and
  command policy rather than introducing a parallel execution path.

- **Correlated lifecycle telemetry**: opt-in `:on-lifecycle` app slots and DSL
  keywords emit
  paired metadata-only `started` and terminal events, while the established
  `:on-invocation` hook remains completion-only. Each pair carries an opaque
  `invocation_id` and an `observer` (`self` or `parent`); these additive
  safe-record fields are a pre-1.0 wire-format evolution. Terminal events are
  `aborted` for SIGTERM, SIGINT, unhandled batch errors, and debug re-signals.
  A supervisor may propagate `CLIME_INVOCATION_ID`, which the outer process
  consumes once, then call `clime-telemetry-append-parent-exit-jsonl` to record
  its observed terminal outcome. `clime-telemetry-lifecycle-jsonl-sink` and
  `clime-telemetry-lifecycle-eld-sink` persist the lifecycle stream.

### Changed

- **HTTP adapter policies**: `clime-serve` validates explicit adapter-policy
  declarations before dispatch, so policy-controlled HTTP requests fail closed
  for unknown or invalid policy keys. Serve introspection continues to expose
  its established wire shape through the shared contract projection.

- **Test preflight**: the standard test command now reads every project source
  and test form and checks balanced parentheses before loading the test runner,
  producing a source location for syntax failures.

### Removed

- **Breaking completion-hook consolidation**: the `:after-execute (CTX EXIT DURATION)` app
  slot, accessor, and runtime path are gone. `clime-app` rejects the removed
  `:after-execute` DSL keyword with a migration error directing callers to
  `:on-invocation`, rather than silently accepting a legacy callback. Unified
  events now expose `provided-params`, `handler-invoked-p`,
  `execution-duration`, `returned-p`, `return-value`,
  `adapter`, and `response-status`; former handler-only observers
  should filter on `handler-invoked-p` and read context, exit code, and
  execution duration from the event.

### Fixed

- Mark value-taking `:multiple` options as repeatable in help text without
  implying that a following positional argument is part of the option.
- Show the target command's full path in shortcut help, including aliases for
  nested commands.
- Preserve structured error envelopes emitted through `clime-out-error`
  instead of nesting them beneath a second `error` key. This retains the
  structured fields used by downstream Clime applications.

## 0.7.1 — 2026-06-04

### Added

- **`:on-invocation` lifecycle hook**: a new app-level hook that fires
  exactly once per invocation across every exit path — successful
  dispatch, runtime handler errors, parse/usage failures, help/version,
  and serve 404s — on all surfaces (`clime-run`, `clime-run-from-values`,
  HTTP serve dispatch, and interactive invoke). The handler receives one
  `clime-invocation-event` (surface, phase, argv, path, params, command,
  context, exit code, error type/message, timing, and active format),
  giving a single first-class sink for audit / JSONL logging without
  per-surface wrappers. `:after-execute` is unchanged.

- **Group-level output formats and JSON-by-default API introspection**:
  `clime-output-format` can now be declared on any `clime-group`, so
  individual subtrees carry their own output formats (app-level formats
  keep precedence). The injected `_api` introspection group
  auto-declares and defaults to JSON, so `/_api/*` endpoints return
  `application/json` even when the app registers no JSON format.

- **Space-separated list values for `:multiple` options**: a `:multiple`
  value option now accepts space-separated values (`--tag a b c`) in
  addition to repeated flags and `:separator` splitting. Greedy
  consumption fires only where unambiguous — at a leaf command (or a
  single-command app/group) with no positional args and no subcommands —
  and stops at the next option-like token, `--`, or end of arguments.
  The `--flag=value` form and non-`:multiple` options are unaffected.

- **`clime-make` pre-load `--eval` injection and built-in `--no-jit`
  flag**: generated polyglot shebang launchers can inject `--eval` forms
  immediately after `-Q`, before the app file loads, via `clime-make
  init` / `update`. A built-in `--no-jit` flag disables native-comp JIT
  compilation for the ephemeral batch process. `--eval` forms must be
  single-line: a form containing a newline or carriage return is
  rejected before the shebang is written, since a multi-line form would
  split the two-line launcher and orphan its version tag.

- **`:children` keyword on `clime-command`**: commands now accept a
  `:children` keyword for inline-group composition, matching `clime-app`
  and `clime-group`. A reusable inline group defined with
  `clime-defgroup` can be shared verbatim across multiple commands (and
  groups) via `:children (list <group>)`, instead of macro indirection.
  Keyword-supplied children merge with body-form children (no
  replacement). The runtime already supported child structs on commands
  (`clime-command` includes `clime-group`); this fills the surface-DSL
  gap so the shared group's options participate fully in parsing, help,
  and `:requires` checking for the hosting command.

- **`:dotenv` app option**: declarative `.env` file loading. Accepts
  `t` (loads `.env` from `default-directory`), a path string, or a list
  of path strings (earlier file wins per key). Values populate
  `process-environment` for the duration of one run so the existing
  `:env` / `:env-prefix` machinery picks them up across every surface
  (CLI, `clime-run-from-values`, `clime-serve` dispatch, and
  `clime-invoke` menu seeding). Real env always wins over `.env`.
  Grammar: bare, double-quoted (`\n`/`\r`/`\t` escapes), single-quoted
  literal, leading `export ` tolerated, `#` comments. Missing files
  silently skipped; malformed files signal `clime-usage-error` with
  file + line. New module: `clime-dotenv.el`.

### Fixed

- **Negatable booleans can be disabled via env and config**: a
  `:negatable` flag with `:default t` can now be set back to `nil`
  through an environment variable (`0`/`false`/`no`) or a config file
  (JSON `false`, sexp explicit `nil`), matching the bidirectional
  contract `:default t` implies. Previously both `clime--apply-env` and
  `clime--apply-config` dropped falsy boolean values, so the only
  disable path was the `--no-X` CLI flag. Plain (non-negatable)
  booleans are unchanged — a falsy env/config value still leaves them
  at their default. Config providers now distinguish "key present and
  false" from "key absent" via an internal sentinel, so unmentioned
  negatable flags keep their defaults. Precedence is unchanged:
  CLI > env > config > default.

- **`:requires` constraints visible across nested inline groups**:
  `clime--find-unsatisfied-requires` now uses `clime-node-all-options`
  instead of the flat `clime-node-options`, so a `:requires` constraint
  declared on an option inside a nested `clime-group :inline t` is
  actually checked at parse time.  Previously, those constraints were
  silently never enforced, allowing CLI inputs that should have been
  rejected to slip through.

## 0.7.0 — 2026-04-20

### Added

- **`clime-serve` module**: HTTP surface for clime apps.  The app tree IS
  the router — URL path segments resolve commands via
  `clime-group-find-child`, and non-matching segments are consumed as
  positional args (supporting path params like `/agent/:id/start`).
  Mirrors `clime-invoke`'s dispatch shape: setup/config runs once at
  startup (two-pass), the tree is deep-copied per request, values are
  seeded from query string (GET) or JSON body (POST) directly into the
  values map.  Exit code → HTTP status mapping (0→200, 2→400, 1→500).
  A `/_routes` endpoint introspects the command tree.  `web-server` is
  vendored under `lib/`; no ELPA dependency.

- **`clime-make serve`**: new subcommand that loads a clime app file
  and exposes it over HTTP via `clime-serve`.  Accepts `--port` /
  `--host` / `--app` / `-L`.  When the file has a clime shebang, load
  paths (`-L $D`, `-L $D/rel`, absolute) and `CLIME_MAIN_APP` are
  parsed from the shebang automatically; `--no-auto-paths` disables this.

- **Path suffix format selection**: URL paths ending with `.json`,
  `.html`, etc. activate the matching `clime-output-format` when
  registered on the app.  The suffix is stripped before tree walking,
  and `clime-out--active-format` is bound for the handler.  Dispatch
  returns `:content-type` derived from the active format.  `_api`
  endpoints auto-default to JSON when the app declares a JSON format.
  Apps without output formats are unaffected — suffixes are literal.

- **Introspection API endpoints**: `/_api/meta`, `/_api/commands`, and
  `/_api/commands/PATH` provide structured introspection of the app tree.
  Endpoints are injected as hidden commands at serve startup — no
  special-case dispatch.  Output uses `clime-out` so the active output
  format drives encoding.  `/_routes` plain-text listing preserved.
  Rest-arg support in `clime-serve--walk-path` enables variable-depth
  paths like `/_api/commands/db/migrate`.

- **After-execute hooks**: new `:after-execute` slot on `clime-app`
  accepts a function or list of functions called after every handler
  execution with `(ctx exit-code duration-secs)`.  Fires across all
  surfaces (CLI, HTTP, interactive) via `clime-run--execute`.  Errors
  in hooks are caught and reported via `message`, never propagated.
  `clime-context` now includes a `start-time` slot (float-time) set
  before handler invocation, available to handlers for timeout/progress
  logic.

- **Config file providers**: new `:config` slot on `clime-app` accepts a
  factory function `(app result) → provider` called between pass-1 and
  pass-2 (after `:setup`).  The returned provider is a lookup function
  `(command-path param-name) → value` used to supply defaults from
  external config files.  Source precedence:
  `user > app > env > config > default > conform`.

- **Built-in providers**: `clime-config-json` and `clime-config-sexp`
  create providers from JSON and plist files respectively.  Both support
  hierarchical inheritance — a param defined at the root level is
  inherited by all commands, and commands can override it with
  command-specific values.

- **`clime-config.el` module**: new module providing the built-in
  provider creators and shared utilities.

- **`clime-nil-handler`**: new macro that wraps a handler so its return
  value is discarded (returns nil), preventing the runner from encoding
  it as output.  Accepts function references or inline bodies, like
  `clime-handler`.

- **`clime-parse-result-param`**: accessor for extracting a param from a
  parse result with an optional default.  Mirrors `clime-param` (for
  contexts), distinguishing nil-valued from absent.

- **`:immediate 'no-confirm`**: `clime-invoke` accepts `'no-confirm` as
  the `:immediate` value to skip `y-or-n-p` confirmation and run the
  handler directly when all params are pre-filled.

### Fixed

- **`clime-invoke` immediate confirmation**: `:immediate t` with all
  params pre-filled now renders the menu buffer before `y-or-n-p`, so
  the user sees the command state they're confirming.  The prompt also
  shows the full command path (e.g. "Run myapp install?").

### Internal

- **`clime-run-from-values`**: shared entry point for running a command
  handler from a pre-built values alist.  Consolidates the
  finalize → context → execute pipeline used by CLI, invoke, and serve
  surfaces.  Returns `(exit-code . output)`.

- **`clime--coerce-string-values`**: type coercion for string values
  from external sources (HTTP query params, JSON bodies).  Called in
  `clime-run-from-values` before finalize.  Uses type-only coercion
  (`clime--coerce-value`) to avoid double-applying `:coerce` transforms.

- **`clime-invoke` section renderers**: `clime-invoke--render-to-string`
  split into four focused renderers (`--render-options`, `--render-args`,
  `--render-children`, `--render-actions`) plus a compact orchestrator.

- **`clime-config.el` added to dist bundle**: the module was missing
  from `DIST_SRCS`, causing `dist/clime.el` to fail on `(require
  'clime-config)`.

## 0.6.1 — 2026-04-07

### Fixed

- **Shebang error handling**: the polyglot shebang now catches load-time
  errors (bad syntax, missing `require`) and prints them to stderr with
  exit code 1, instead of silently exiting 255.  Shebang format bumped
  to v2.

- **`clime-check-paired` values preservation**: the paired conformer
  returned nil when no members were set, wiping the entire values map
  during finalization.  Commands with `clime-zip` and positional
  arguments no longer lose their parsed values.

### Internal

- **`clime-usage-error` plist protocol**: signal data unified to
  `(MSG &rest PLIST)` with optional `:path` and `:params` keys.
  Readers use `plist-get` instead of positional access.  The parser's
  error enrichment preserves existing plist keys when adding `:path`.

## 0.6.0 — 2026-04-02

### Type system

- **Registry-based types**: `:type` now accepts type specs — symbols
  or S-expression lists — that resolve via a type registry.  Built-in
  types: `string`, `integer`, `number`, `boolean`, `json`, `file`,
  `directory`, `path` (short aliases: `str`, `int`, `num`, `bool`,
  `dir`).  Parameterized forms support constraints:
  `(integer :min 1 :max 65535)`, `(string :match "^[a-z]+$")`,
  `(file :must-exist t)`.  Composite types: `(member "json" "csv")`
  for string enums with completion, `(const "off")` for exact match,
  `(choice (integer :min 1) (const "off"))` for union types (first
  match wins).

- **`clime-deftype`**: define and register custom types.  The macro
  creates a constructor function and registers it — the type is
  immediately usable in `:type` specs.

- **Type-aware help and invoke**: CLI help appends the type description
  after help text — e.g., `(integer 1–65535)`.  Invoke prepends it in
  the desc column.  Redundancy suppression hides the hint when it
  duplicates choices.  Composite types provide `:choices` for invoke
  completion automatically.

- **Breaking: function `:type` removed**: `:type` no longer accepts a
  bare function.  Use `clime-deftype` to register a named type, or use
  `:coerce` for ad-hoc transforms.

### Invoke

- **`:key` slot**: options, arguments, commands, and groups now accept
  `:key` to set the preferred single-char key in the `clime-invoke`
  menu.  Overrides the auto-derived key (flag letter for options, first
  letter of name for commands).  Collisions fall back to auto-assignment.

- **`:ask` and `:immediate` keywords**: `clime-invoke` accepts `:ask`
  and `:immediate` for pre-menu prompting and immediate execution.
  `:ask t` prompts for all required params via minibuffer before showing
  the menu; `:ask '(param ...)` prompts for specific params.
  `:immediate t` runs the handler directly after prompting, bypassing
  the menu — enabling `clime-invoke` as a drop-in for interactive Emacs
  commands.  The menu is displayed during the ask phase with live value
  updates.

- **3-column layout**: menu reordered from Key|Desc|Value|Env to
  Key|Value|Desc for easier value scanning.  Compact choices format
  (`json|(csv)|html`), env-derived values (`($=/path)`) in value
  column, env annotation (`[$VAR]`) in description.

- **Desc column annotations**: required, multi, and type hints are
  prepended to the description — e.g.,
  `(required) (file existing) The .el file to set up`.

### Features

- **`:optional` keyword**: `clime-arg` and `clime-opt` accept
  `:optional` as the inverse of `:required`.  Mutually exclusive with
  `:required` (error if both present).

- **`clime-defopt` templates with `:type`**: parameter templates now
  support `:type`, with per-instance overrides via `:from`.

### Internal

- **Values map as single source of truth**: the runtime data carrier
  for both parse and invoke is now a values map — an alist of
  `(NAME :value V :source S)` entries with optional `:error` key.
  Struct slots `:value` and `:source` removed from `clime-param`.
  Dynamic vars `clime--building-values` and `clime--parse-values`
  removed; values map threaded as a local.  Conformer errors accumulate
  as `:error` entries before signaling a compound error.

## 0.5.0 — 2026-03-25

### Breaking changes

- **`:env` opt-in required**: options no longer auto-derive env var
  names from `:env-prefix` alone.  Add `:env` (or `:env t`) to each
  option that should participate in env var resolution.  Explicit
  `:env "SUFFIX"` still works as before.

### Features

- **`clime-invoke` structured return**: `clime-invoke` now returns
  `(:params PLIST :exit EXIT :output OUTPUT)` instead of just the
  params plist.  `:exit` is the handler exit code (integer or nil if
  the user quit), `:output` is the captured handler output string.
  Enables programmatic pipelines without inspecting buffer side effects.

- **Help env annotations**: CLI `--help` output now shows env var names
  on options that participate in env resolution.  Format: `[$VAR]` or
  `[$VAR=value]` when the variable is set in the environment.

- **Help `(required)` annotation**: options marked `:required` with no
  `:default` display a `(required)` suffix in help text.

- **`:conform` accepts 1-arg and 2-arg signatures**: option/arg
  conformers can use `(lambda (val) ...)` (value only) or
  `(lambda (val param) ...)` (value + param struct).  Arity is
  detected automatically.

- **Invoke: conformer inline validation**: the validation pipeline now
  runs param conformers in the invoke menu after every mutation,
  attributing errors to specific options inline.

- **Invoke: locked conformer groups**: when an inline group member is
  locked (e.g. via alias `:vals`), the entire conformer group is locked
  in the invoke menu.

- **Invoke: locked option metadata**: locked options display their full
  metadata (value, source) in the invoke menu instead of being hidden.

- **Invoke: visibility toggle**: `?` key cycles through three display
  modes — `normal` (default), `all` (reveals hidden items with
  annotation), `clean` (also hides deprecated).  Current mode shown in
  footer.

- **`make strip` command**: strips shebangs from tracked `.el` files
  before commits.  `CLIME_MAKE` env var available in batch mode.

### Fixes

- **`:env-prefix` with explicit `:env` suffix**: `:env-prefix` now
  correctly prepends to an explicit `:env` suffix instead of replacing
  it.

- **Alias `:vals`/`:defaults` in inline groups**: alias preset values
  now correctly resolve options inside mutex/zip groups.

- **Help: inline group children**: `--help` now displays options from
  inline group children (mutex/zip) in categorized sections.

- **Invoke quit/back keys**: reworked to `ESC`/`DEL`, freeing `q` for
  user app bindings.

## 0.4.0 — 2026-03-19

### Option groups

- **`clime-mutex`**: declare mutually exclusive options as a named group.
  At most one member can be set; the winner's name is injected as a
  derived key in ctx.  Supports `:default` for a fallback when no member
  is chosen.

  ```elisp
  (clime-mutex output-format
    (clime-opt json ("--json") :bool)
    (clime-opt csv  ("--csv")  :bool))

  ;; In handler:
  (clime-ctx-get ctx 'output-format) ;; => 'json, 'csv, or nil
  ```

- **`clime-zip`**: declare paired options that must be used the same
  number of times.  Values are zipped into a list of alists in ctx.

  ```elisp
  (clime-zip mappings
    (clime-opt from ("--from"))
    (clime-opt to   ("--to")))
  ;; --from a --to b --from c --to d
  ;; => (((from . "a") (to . "b")) ((from . "c") (to . "d")))
  ```

- **`clime-check-exclusive` and `clime-check-paired`**: factory functions
  for building node conformers programmatically.  Used internally by the
  DSL forms above; available for direct use in dynamic app construction.

### Conform system

- **Node-level `:conform`**: commands, groups, and apps now accept a
  `:conform` slot with signature `(params, node) → params`.  Runs
  during finalization in leaf→root order, after individual option/arg
  conformers.  Multiple conformers per node are supported (list of
  functions, threaded).

- **Option/arg `:conform` signature change**: updated from `(value)` to
  `(value, param)`.  Conformers can now inspect the param struct
  (name, flags, type, etc.).

- The cohort system (`:mutex`/`:zip`/`:cohort` slots on options,
  `clime-cohort` struct) has been replaced by the unified `:conform`
  mechanism.  `clime-mutex` and `clime-zip` DSL forms are the
  recommended migration path.

### Interactive menu (`clime-invoke`)

- **Rewritten as a lightweight `read-key` menu**, replacing the
  `transient.el` dependency.  The app tree IS the menu — no separate
  prefix/suffix definitions.  Groups become nested menus, options cycle
  with `-X` or set directly with `=X`, `RET` runs, `q` returns.  Zero
  external dependencies.

- **Inline validation**: the validation pipeline runs after every
  parameter mutation.  Per-param errors shown inline (`← error text`);
  conformer and `:requires` errors shown in the header.

- **`=` prefix for direct input**: `=` then an option key opens
  `completing-read` (choices) or `read-string` (counts) instead of
  cycling.

- **Prefix state feedback**: pressing `-` or `=` highlights option keys
  with the prefix (`-v`/`=v`) and dims non-option keys.

### Form composition

- **`clime-defcommand` and `clime-defgroup`**: define reusable command
  and group forms as `defvar` values, composable across files:

  ```elisp
  (clime-defcommand my-show
    :help "Show a resource"
    (clime-arg id :help "ID")
    (clime-handler (ctx) ...))

  (clime-app myapp
    :version "1.0"
    :children (list my-show)
    (clime-command add ...))
  ```

- **Keyword merge in containers**: `clime-app`, `clime-group`, and
  `clime-command` accept `:options`, `:args`, `:children`, and
  `:output-formats` keywords holding runtime list expressions.  Merged
  with inline DSL forms (keyword items first, then inline).

### DSL improvements

- **`clime-opt`** is now the canonical short form for options (matching
  `clime-arg`).  `clime-option` remains as a long-form alias.

- **Bare boolean keywords**: write `:bool :hidden` instead of
  `:bool t :hidden t`.  Works across all DSL forms.

- **`:examples` slot**: structured example invocations on commands,
  groups, and apps.  Rendered as a two-column "Examples:" section in
  `--help`.

- **`clime-param` base struct**: `clime-option` and `clime-arg` now
  share a common base with universal accessors (`clime-param-name`,
  `clime-param-help`, etc.).

- **Construction-time validation**: `clime-make-app` validates the
  entire tree at definition time — duplicate flags, option names, child
  names, and ancestor collisions.  Errors caught immediately, not at
  first parse.

### Changed

- **`clime-app` macro** now expands to `(progn (defvar NAME) (setq
  NAME ...))`.  Re-evaluating the form updates the variable in place.

- **`clime-reload`** self-reloads `clime.el` first and clears face specs
  before reloading optional modules, so `defface` changes take effect.

- **Auto-mutex on output formats removed**: use `clime-mutex` or node
  `:conform` with `clime-check-exclusive` for output format exclusivity.

### Fixed

- Resolved aliases now have correct parent refs, fixing ancestor option
  inheritance through aliases.
- Invoke menu exit code now reflects errors accumulated during handler
  execution.
- `clime-help-requested` in invoke menu no longer signals an unhandled
  error.

## 0.3.0 — 2026-03-13

### Changed

- **`:bool` replaces `:flag`**: the `:flag t` DSL shorthand is renamed to
  `:bool t` to avoid confusion with the `:flags` slot (list of flag
  strings).  `:flag t` still works but emits a deprecation warning.

- **Alias struct**: `clime-alias-for` now creates a `clime-alias` node
  (a `clime-node` subtype) instead of a `clime-command` with alias
  slots.  The DSL is unchanged; this is an internal refactor that
  enables future group aliasing.

- **Format-driven output**: replaced `clime-output-mode` symbol variable
  with `clime-out--active-format` (always a `clime-output-format` struct).
  Every output mode — including default text — is a format struct with
  `:encoder`, `:error-handler`, `:finalize`, and `:streaming` slots.  No if/else
  branching in output functions.  Handlers query the active format via `(clime-out-format)`.
  The `:json-mode` DSL keyword is unchanged (deprecated).

- **DSL forms are real macros**: `clime-option`, `clime-arg`,
  `clime-command`, `clime-group`, `clime-alias-for`, `clime-handler`
  are now `defmacro`/`cl-defmacro` forms.  Each produces its struct
  when evaluated standalone (REPL-friendly).  Standard `emacs-lisp-mode`
  keyword completion works inside any DSL form — no custom capf needed.

- **JSON output accumulation**: in JSON mode, `clime-out` calls are
  buffered and flushed as a single JSON array (2+ items) or bare object
  (1 item) after the handler returns.  Replaces the previous NDJSON
  behavior.  Use `clime-out-emit` for explicit NDJSON when needed.
  Handler return-value wrapping in `{success, data}` envelope is
  preserved when no `clime-out` calls are made.  Errors accumulate
  via `clime-out-error` and are passed to finalize — errors take
  priority over items and retval in the default envelope.

- **`clime-output-format` DSL form**: declares output modes as first-class
  CLI options.  Derives from `clime-option`, inheriting `:mutex`,
  `:hidden`, `:category`, etc.  Supports `:finalize` for custom envelope
  shapes and `:streaming` to bypass the accumulator.  `:json-mode t` is
  kept as deprecated sugar.  Multiple output formats are auto-mutexed.

### Added

- `clime-alias-for` DSL form: declare a command as an alias for a nested
  command path.  Copies args, options, and handler from the target at init
  time, eliminating boilerplate when exposing nested commands at a higher
  level.  Supports `:help`, `:aliases`, `:hidden`, `:category` overrides,
  transitive resolution, and circular chain detection.
  - `:defaults '((name . value) ...)` — override default values on
    copied options.  Visible in help, overridable by CLI.
  - `:vals '((name . value) ...)` — lock option values.  The option
    is removed from CLI and help; the value is injected into params
    unconditionally.
- `clime-invoke`: interactive transient.el UI for clime apps.  Auto-generates
  menus from `clime-app` definitions — groups become nested prefixes, options
  become infixes, leaf commands get a "Run" action.  Requires the `transient`
  package (ships with Emacs 29+).
- `clime-reload`: force-reload all clime modules in dependency order during
  development, including optional modules (`clime-invoke`, `clime-make`) if
  already loaded.  Invalidates the invoke prefix cache.
- `clime-run-batch` is now a no-op in interactive Emacs (previously called
  `kill-emacs`), with a warning message.
- Terminal-width-aware help text wrapping: help descriptions, epilog text,
  and table right-columns now wrap at the terminal width.  Auto-detects
  from `COLUMNS` env var (fallback 80, minimum 40).  Override with
  `clime-help-width` variable.
- DSL indent rules: `lisp-indent-function` properties on `clime-option` (2),
  `clime-arg`, `clime-command`, `clime-group`, `clime-handler` (1) for
  correct Emacs indentation.
- `clime-main-script-p` guard on `clime-make.el` entrypoint: `(require
  'clime-make)` from interactive Emacs no longer triggers the CLI.
- `:deprecated` slot on options, args, commands, and groups.  Accepts a
  string (migration hint) or `t` (generic).  Shows "(deprecated)" in help
  output and emits a warning to stderr at runtime.  Combine with `:hidden t`
  for silent deprecation.
- `:negatable` slot on options: auto-generate `--no-X` variants for
  boolean flags.  `--no-X` explicitly sets the param to nil, allowing
  handlers to distinguish unset/true/false (ternary state).  Implies
  boolean (no `:bool t` needed).  Help renders `--flag / --no-flag`.
- `clime-param` accessor: `(clime-param ctx 'name default)` returns
  the param value if set (even nil), or DEFAULT if absent.  Complements
  `clime-ctx-get` for ternary-aware param access.
- `:mutex` slot on options: declare mutually exclusive option groups.
  Options sharing the same `:mutex` symbol (e.g. `:mutex 'output-format`)
  are validated to be mutually exclusive — at most one may be set per
  invocation.  Defaults on mutex siblings are suppressed when any member
  is explicitly set (CLI or env var).
- `:requires` slot on options: declare directional dependencies between
  options.  `:requires '(reason)` on `--skip` means `--skip` can only
  be used when `--reason` is also provided.  Validates after env vars
  are applied; defaults do not satisfy the requirement.  Supports
  one-way deps, multi-deps, and cross-level (ancestor) options.
- `:zip` slot on options: declare paired option groups where `:multiple`
  options must be used the same number of times.  Values are zipped into
  a list of alists available in ctx under the group name.  Implies
  `:multiple t`.
- `clime-output-format`: DSL form for declaring output formats.  Derives
  from `clime-option` — supports `:finalize` (custom envelope function),
  `:streaming` (bypass accumulator for NDJSON), and all standard option
  keywords (`:mutex`, `:hidden`, `:category`, etc.).
- `clime-out-emit`: emit NDJSON immediately, bypassing the output
  accumulator.  For streaming use cases where per-call emission is
  desired.  (Renamed from `clime-output-stream`.)
- `clime-out-format`: return the active output format's name symbol
  (e.g. `text`, `json`).  (Renamed from `clime-output-name`.)
- `clime-out--finalize-default`: named default finalize function.
  Signature: `(items retval errors)`.  Priority: errors → `{error}`
  envelope, items → array/bare, retval → `{success, data}`, nil → nil.
- `clime-out-error`: report errors via the active format.  Streaming
  formats dispatch immediately; buffered formats accumulate errors for
  finalize.  (Renamed from `clime-output-error`.)
- `examples/cloq.el`: demo app wrapping org-ql into a CLI tool,
  showcasing output formats, aliases, and JSON mode.

### Removed

- `clime-format-error` defvar and `clime--format-error-default`: error
  formatting is now handled by the `:error-handler` slot on each
  `clime-output-format` struct.
- `clime-output-mode-json-p` (deprecated): use
  `(eq (clime-out-format) 'json)` instead.

### Fixed

- Inline group names are now excluded from user-facing error paths and
  "Try X --help" hints (internal parse path still includes them).

## 0.2.0 — 2026-03-10

### Added

- Ancestor option propagation: options from any ancestor (app, group) are
  now available to all descendant commands, with a "Global Options:" section
  in help output
- Two-pass parse with `:setup` hook: app-level initialization runs after
  pass-1 (argv parsed) but before pass-2 (dynamic choices validated, env/defaults applied).
  Enables config loading that influences lazy `:choices` and `:default` functions.
- `clime-params-plist`: convert context params to keyword plist, eliminating
  `clime-let` + plist reconstruction boilerplate
- `:conform` slot on options and args: pass-2 value conformer that runs
  after env vars are applied but before defaults.  Validates and
  transforms external input (CLI + env); defaults skip conforming.
  Pipeline: type → `:coerce` → choices → env → `:conform` → defaults.
- `clime-defopt` and `clime-defarg`: reusable parameter templates.
  Define option/arg slot defaults once, inherit via `:from` in any
  command.  Explicit slot values override the template.
- `clime-parse-finalize`: public API for explicit pass-2 control
- `:separator` slot on options: split a single value into a list
  (e.g. `--tags=a,b,c` with `:separator ","` yields `("a" "b" "c")`)
- `:category` slot on commands, groups, and options: group items under
  named sections in help output (e.g. `Admin:`, `I/O:`)

- `scaffold` command: auto-detect `clime-app` symbol in a file and insert
  `;;; Entrypoint:` boilerplate with `clime-main-script-p` guard.  Uses
  `(provide 'FEATURE)` for the guard symbol when present, falls back to the
  app symbol.
- `quickstart` command: composes `scaffold` + `init` in one shot.  Auto-detects
  `CLIME_MAIN_APP` from the `clime-app` form (explicit `-e` overrides).
  Accepts all of `init`'s flags (`--self-dir`, `-R`, `--standalone`, etc.).

- `init --self-dir` and `init --rel-load-path` now resolve symlinks at runtime
  via `realpath`, so relative load paths work correctly when the script is
  invoked through a symlink

### Changed

- Shebang tag changed from `# clime:X.Y.Z` to `# clime-sh!:vN`, separating
  the shebang format version from the library version
- `init` refuses to downgrade a newer shebang format version (use `--force`
  to override); detects and upgrades legacy `clime:X.Y.Z` tags automatically
- Renamed `:group` option slot to `:category` (avoids confusion with `clime-group`)
- Help renderer rewritten as a collect-and-render pipeline, improving inline
  group handling and enabling category-based section grouping
- Static `:choices` (literal lists) validated in pass 1; dynamic `:choices`
  (functions) deferred to pass 2
- `bundle --main` now takes a file path (was a symbol name); the main file's
  code is wrapped in a `clime-main-script-p` guard and placed in an
  `;;; Entrypoint:` section
- `bundle` strips `;;; Entrypoint:` sections from source files instead of
  using regex to remove `(clime-run-batch ...)` forms
- `bundle` errors if source files contain `(clime-run-batch ...)` in their
  library section (must be below `;;; Entrypoint:` marker)

## 0.1.1 — 2026-03-09

### Added

- `:choices` and `:coerce` slots for option/arg value validation
- `--help` before subcommand now works (`--help install` = `install --help`)
- Help epilog support, `:doc` alias for `:help`, multiline truncation in listings
- Help hint includes full command path on errors
- `clime-version` constant
- Version-tagged `init` headers with automatic update support
- Rest args collector recognizes known options (boolean and value)
- `init --self-dir` adds runtime `$(dirname "$0")` load path to shebang
- `init --rel-load-path` (`-R`) adds load paths relative to script dir at runtime
- `:choices` now accepts a function for lazy evaluation at parse/help time
- Inline groups (`:inline t`): promote a group's children to parent level for dispatch and help

### Fixed

- Shebang now enables `lexical-binding` via read/eval loop (the polyglot
  `":"` prefix prevented Emacs from recognizing the `-*-` cookie)

### Changed

- Renamed `clime-app.el` to `clime-make.el` (clearer purpose)
- Comprehensive README rewrite with full feature documentation

## 0.1.0 — 2026-03-06

Initial release.

- Declarative DSL (`clime-app`, `clime-command`, `clime-group`, `clime-option`, `clime-arg`)
- Single-pass CLI argument parser
- Auto-generated `--help` and `--version`
- Boolean flags, count flags, multiple values, optional args, rest args
- Environment variable fallback with auto-derived names
- Stdin reading via `-` sentinel
- JSON output mode (`--json`)
- Type coercion (string, integer, number)
- Nested command groups
- `bundle` command for single-file distribution
- `init` command for polyglot shebang headers
