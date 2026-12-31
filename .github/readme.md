# Flame

**Flame** is the Soundness REPL: an interactive, live-highlighted Scala 3 read-eval-print
loop. It was extracted from the [Soundness](https://soundness.dev/) monorepo into its own
project, and now depends on the published Soundness release.

## Installing

```sh
curl -fsSL https://propensive.dev/flame | sh
```

installs the `flame` executable for your platform (macOS or Linux, x64 or arm64) into
`~/.local/bin` (or `$FLAME_INSTALL_DIR`), verifying it against the digest published with the
release. Each [GitHub release](https://github.com/propensive/flame/releases) also carries the
per-platform executables (including `flame-windows-x64.exe`), the `flame` polyglot bootstrap
script, and the library jars. The first run fetches flame's externalized dependencies; later runs
start instantly.

A session warms up in the background while its first line is being typed — the compiler loads, and
a few throwaway lines are run in a scratch session — with a gauge above the prompt until it is done,
so that the first line is answered about as quickly as any other. Set `FLAME_NOPRIME` in the
daemon's environment to turn this off.

A line that fails for want of a given is rejected at once, with the compiler's own message, and
Soundness's advice on the missing given — which givens would do, and what each lacks — follows a
few seconds later in its place. The advice is sought only then: it is kept out of every other
compile, where merely being in scope cost each line a search for it.

## The standard command line

Flame is a [Pyrocosm](https://github.com/propensive/pyrocosm) tool, so it shares the command line
every Pyrocosm tool has, alongside its own `listen`:

```sh
flame about       # flame's version, its executable, the daemon's pid and uptime, and its config files
flame install     # install shell tab-completions and the manpage (--force overwrites the manpage)
flame serve       # serve the web REPL from the daemon, in the background, at http://localhost:8090/flame/
flame serve stop  # stop serving it
flame quit        # stop the background daemon, and the web REPL if it is serving one
flame --version   # (or -v) just the version
```

Flame reads two [TEL](https://soundness.dev/) files: the project's `.pyrocosm/flame/config.tel`,
found by walking up from the working directory as `.git` is found, and the user's
`~/.config/flame/config.tel` (under `$XDG_CONFIG_HOME` if set), the project's taking priority. Both
accept the keywords documented in `src/client/flame.Workspace.scala` (`set`, `language`,
`classpath`, `port`, `host`, `join`, `create`, `history`), and two more that Pyrocosm reads: a bare
`serve` keeps the web REPL running in the daemon, for as long as the daemon lives — so it is
simply there, at `http://localhost:8090/flame/`, without a `flame serve` ever being run — and
`flame quit` brings it down. That address is the machine's Pyrocosm hub, which serves every
Pyrocosm tool's front-end under one origin: on port 8090, or on a free port while something
else has 8090, and `flame serve` and `flame hub log` say which. `port` serves the REPL on a port
of its own as well. A user file that does just that:

```
tel 1.0
port 8192
serve
```

## Agents

Flame's daemon is a [Model Context Protocol](https://modelcontextprotocol.io/) server, through
which an agent uses the REPL as a person does: it opens a session for a project or joins one
there is, submits code to it, and reads what came back. The machine's Pyrocosm hub serves its
tools with every other Pyrocosm tool's, at `http://localhost:8090/mcp`, as `flame_evaluate`,
`flame_sessions` and the rest. A session is the same one whoever is in it: one an agent opens
is there for `flame --join`, and an agent may submit to one a person started.
[doc/mcp.md](../doc/mcp.md) lists the tools.

## Modules

`core`, `web` and `client` are released to GitHub Releases under `dev.propensive` (as
`flame-core`, `flame-web`, `flame-client`), using the same publishing settings as Soundness.

- **`core`** — the REPL engine. It drives the Scala 3 compiler to evaluate input, so it
  depends on `org.scala-lang:scala3-compiler_3` in addition to its Soundness components.
- **`web`** — the web front-end's parts (`flame.WebRepl`) and the REST API, driving the same `core`
  engine; `client` serves them, as `flame serve`.
- **`client`** — the interactive front-end library: `flame.Client.run` and its command dispatch,
  and the MCP server (`flame.McpServer`), which the daemon serves from its start.
  `flame listen <port>` runs a REPL server; bare `flame` is a terminal REPL in the daemon's
  sessions, which the web front-end's pages and its REST API are in too.
- **`launcher`** — the invocation point, alone in its own module: just
  `@main def repl = externalize(Client.run())`. It depends on `client`/`core`/`web` as **published
  coordinates** (resolved from `~/.ivy2/local`), so Burdock's `externalize` records their jar
  hashes and the repackager turns them into on-demand downloads rather than inlining them (see
  below).
- **`test`** — a [Probably](https://github.com/propensive/probably) test suite.

## Building

```sh
make run                     # publish libs locally, build & start the REPL (no release needed)
make test                    # compile and run the test suite
make flame                   # assemble, repackage with Burdock, emit the `flame` executable
make install                 # copy it to ~/.local/bin
# A release is cut by tagging, not by make: `git tag -s X.Y.Z && git push --tags` (below).
```

The build compiles with the [proscala](https://github.com/propensive/proscala) fork of the Scala
compiler (the toolchain Soundness itself is built with), downloaded on demand from its GitHub
release and cached under `~/.cache/soundness/proscala`.

## Dependencies

Soundness and Pyrocosm are released as per-component jars on GitHub Releases, each embedding its
own POM. The versions are pinned in `etc/refs`; `make sync-deps` installs them into
`~/.ivy2/local`, from which the build resolves the `dev.propensive:<library>-<component>`
coordinates named in `build.mill`. Flame's `core` module (and so the REPL session classpath) takes
a curated set of components: everything flame's own sources use, plus the everyday Soundness
libraries a REPL user expects to reach through `import soundness.*`.

## Releasing

A release is cut by tagging. Wait for CI to go green on the commit, and then:

```sh
git tag -s X.Y.Z && git push --tags
```

The tag fires `.github/workflows/release.yml`, which runs the shared `release.sh` in
[propensive/.github](https://github.com/propensive/.github) — the same script the whole
ecosystem releases with; what flame needs beyond the common path is the four lines in
`etc/release`. Nothing is published until the gates pass: a signed, GitHub-verified tag, a CI
run already green on that exact commit, and every dependency pin a published release. If a later step fails, the release and the tag are both deleted from
origin.

It then publishes in two ordered steps: first the three library jars, exactly as published
locally, so that GitHub records the digests Burdock hashed at compile time; then — once those
digests are indexed — the launcher is assembled and repackaged against them, and the script
verifies that every library externalized to this release's URLs before uploading one executable
per platform (`flame-{linux,macos}-{x64,arm64}`, `flame-windows-x64.exe`), the `flame` polyglot
bootstrap script, and the generated `install.sh` that `https://propensive.dev/flame` redirects
to.

## Native launcher (Burdock)

The `launcher` module's single source wraps the entry point in [Burdock](https://soundness.dev/)'s
`externalize`, which at compile time records the SHA-256 of every jar on the launcher's classpath
into `META-INF/burdock.deps` and caches the jars under `~/.cache/burdock`. Running

```sh
make flame
```

assembles the launcher and runs `soundness.repackage`, which rewrites the JAR so that every
dependency whose exact bytes are resolvable — on Maven Central (via deps.dev) for third-party
libraries, or as a release asset of the flame, Soundness or proscala repositories — becomes an
on-demand `Burdock-Require` download, while anything unpublished is inlined from the cache. Until
the flame libraries are released, a local `make flame` inlines them; a release is what
externalizes them.

## License

Flame is made available under the [Apache 2.0 License](/LICENSE).
