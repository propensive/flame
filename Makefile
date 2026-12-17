# Build the invocation-point `launcher` module as a plain (clean, no shell-preamble) assembly JAR.
# `launcher` depends on flame-client (and, through it, flame-core and flame-web) as PUBLISHED
# coordinates resolved from ~/.ivy2/local, so the libraries are published there FIRST — otherwise
# the launcher silently builds against whatever was last published (a release's jars, say, whose
# bytes then externalize to that release's download, and local changes never reach the executable).
# `clean flame.launcher` for the same reason as in `run`: the coordinate is fixed, so Mill's cached
# resolution would not notice the fresh publish.
assembly: publishLocal
	./mill clean flame.launcher
	./mill flame.launcher.assembly

# Releases are cut by tagging, not by make. Tag a commit CI has passed, with `git tag -s
# X.Y.Z && git push --tags`: the tag fires .github/workflows/release.yml, which runs the shared
# release.sh in propensive/.github. That gates on a signed tag, on CI already being green on that
# very commit, and on every pin being a release; publishes the library jars; repackages the
# executables against them; and generates the notes. If anything fails, the release and the tag
# are both deleted, so a retry is `git tag -d X.Y.Z && git tag -s X.Y.Z && git push --tags`. What
# this repository needs beyond the common path is declared in etc/release. This target survives
# only to say so.
release:
	@echo "Releases are triggered by tags, not by make. Once CI has passed on the commit:" >&2
	@echo "" >&2
	@echo "    git tag -s X.Y.Z && git push --tags" >&2
	@echo "" >&2
	@echo "See propensive/.github." >&2
	@exit 1

# Publish the libraries to the local ~/.ivy2 (the launcher resolves them from there; burdock will
# NOT externalize a locally-published copy unless its bytes match a release asset).
publishLocal:
	./mill flame.core.publishLocal + flame.web.publishLocal + flame.client.publishLocal

# Repackage the launcher assembly into a self-fetching launcher with Burdock. The
# `burdock.externalize` macro wrapping `flame.repl` (in src/launcher/flame_launcher.scala) has
# already embedded `META-INF/burdock.deps` at compile time; running the repackager rewrites the JAR
# in place so published dependencies become on-demand `Burdock-Require` URLs and unpublished ones
# are inlined from `~/.cache/burdock`.
#
# Three publication homes are consulted: Maven Central (hashes resolved via deps.dev) for the
# third-party dependencies, and — via the `--github` hints — the release assets of the flame,
# Soundness and proscala repositories, whose per-jar SHA-256 digests the repackager matches against
# the classpath. The Soundness jars synced into `~/.ivy2/local` are the release assets byte-for-byte,
# and the proscala release publishes the same jars its tarball carries, so both the components and
# the fork toolchain externalize; the flame libraries externalize only once released (`make
# release`), and are inlined otherwise. Set GITHUB_TOKEN to lift the API rate limit.
flame.jar: assembly
	cp out/flame/launcher/assembly.dest/out.jar flame.jar
	java -cp flame.jar soundness.repackage --github propensive/flame,propensive/pyrocosm,propensive/soundness,propensive/proscala

# Package the repackaged JAR as a native executable for this machine with the pinned `xek` builder
# (fetched into dist/xek and verified against etc/xek.tsv), requiring Java 25 as releases do.
flame: flame.jar xek-fetch
	dist/xek build --java-min 25 --java 25 flame.jar flame

# Fetch the pinned `xek` builder into dist/xek.
xek-fetch:
	./etc/shared xek-fetch.sh

install: flame
	cp flame ${HOME}/.local/bin/

# Run the REPL locally WITHOUT a release: publish the libraries, assemble the launcher, and run it
# directly (no burdock repackage, so the local library jars are simply bundled).
run: assembly
	java -jar out/flame/launcher/assembly.dest/out.jar

# Build and run the web front-end (serves the REPL on http://localhost:8080/).
web:
	./mill flame.web.assembly
	java -jar out/flame/web/assembly.dest/out.jar

# Compile and run the test suite with fume, which discovers the suite from the assembly named in
# .pyrocosm/fume/config.tel (relative to this directory). Extra selection terms go in TESTS, e.g.
# `make test TESTS='tag:repl'`. CI runs the same command (the shared workflow installs the fume
# pinned in etc/tools). `make test-plain` is a fume-less fallback: `flame.runTests` (src/test/flame_test_main.scala) drives `Tests.invoke` in-process, since
# a probably `Suite` has had no `main` of its own since Soundness 0.65.0.
test:
	./mill flame.test.assembly
	fume run -c out/flame/test/assembly.dest/out.jar $(TESTS)

test-plain:
	./mill flame.test.assembly
	java -cp out/flame/test/assembly.dest/out.jar flame.runTests

# Measure how long a session's first lines take against the same lines repeated, in one fresh JVM
# (`flame.firstLine`, src/test/flame_bench.scala). ARGS: `--sessions` opens the session as a
# front-end does, so that it is warmed up in the background; `--wait <ms>` idles before the first
# line, as a user typing does; `--settle` waits for the warm-up and prints its steps.
# `FLAME_NOPRIME=1 make bench ARGS=--sessions` is the same without the warm-up.
bench:
	./mill flame.test.assembly
	java -cp out/flame/test/assembly.dest/out.jar flame.firstLine $(ARGS)

# Measure whether a line costs more the more lines its session already holds, and what an
# abandoned session leaves behind (`flame.longSession`, src/test/flame_bench.scala). ARGS:
# `--lines <n>` and `--every <k>` size the session and space the measurements; `--abandon <m>`
# opens and abandons `m` sessions instead, as `m` launches of a client do, and `--close` ends each
# connection as the server does when its client has gone; `--cpu` times by processor time.
bench-long:
	./mill flame.test.assembly
	java -cp out/flame/test/assembly.dest/out.jar flame.longSession $(ARGS)

# Measure a lookup of Fuel's help in the share Fuel publishes, against a map held in memory
# (`flame.helpLookup`, src/test/flame_bench.scala). ARGS: the number of entries (10000).
bench-help:
	./mill flame.test.assembly
	java -cp out/flame/test/assembly.dest/out.jar flame.helpLookup $(ARGS)

# Measure what a line which prints costs the interface showing it, chunk by chunk
# (`flame.streamedOutput`, src/test/flame_bench.scala). ARGS: `--chunks <n>` (4000), `--entries
# <m>`, the settled entries the transcript holds beforehand (200), and `--runs <r>` (5).
bench-output:
	./mill flame.test.assembly
	java -cp out/flame/test/assembly.dest/out.jar flame.streamedOutput $(ARGS)

# Check every source against Consequent Style and the project's own rules with flare (the
# release pinned in etc/tools; `make tools` installs it), as configured in
# .pyrocosm/flare/config.tel. Findings are warnings, and CI does not run this; PATHS restricts the
# check to files beneath them.
check:
	flare check $(PATHS)

# Install the commands pinned in etc/tools (fume) through their releases' installers.
tools:
	./etc/shared tools.sh

# Publish HEAD's libraries as a snapshot — a `snapshot-<hex>` pre-release named by the filtered
# tree of the commit, at version `<next version>-<hex>` — for a dependent repository to pin in
# its etc/refs before the next release. `LOCAL=1` stages and installs without publishing.
# The last line printed is the pin. See snapshot.sh in propensive/.github.
snapshot:
	./etc/shared snapshot.sh flame "$$(./mill show flame.client.publishVersion | tr -d '"')"

# Delete snapshot pre-releases older than DAYS (default 60) days.
snapshot-prune:
	./etc/shared snapshot-prune.sh flame $(DAYS)

dev:
	./mill -w flame.client.compile

.PHONY: bench bench-long bench-help bench-output check xek-fetch tools snapshot snapshot-prune assembly release publishLocal run web test test-plain dev install
