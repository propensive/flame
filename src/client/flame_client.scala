                                                                                                  /*
┏━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━┓
┃                                                                                                  ┃
┃                       ╭────────╮╌──╮                                                             ┃
┃                       │   ╭────╯   │                                                             ┃
┃                       │   │    │   │                                                             ┃
┃                       │   ╰──╮ │   │╭─────────╮╭───╮╌────╮╌────╮╭────────╮                       ┃
┃                       │   ╭──╯ │   ││   ╭─╮   ││   ╭─╮   ╭─╮   ││   ╭─╮  │                       ┃
┃                       │   │    │   ││   │ │   ││   │ │   │ │   ││   ╰─╯  │                       ┃
┃                       │   │    │   ││   │ │   ││   │ │   │ │   ││   ╭────╯                       ┃
┃                       │   │    │   ││   ╰─╯   ││   │ │   │ │   ││   ╰────╮                       ┃
┃                       ╰───╯    ╰───╯╰────╌╰───╯╰───╯ ╰───╯ ╰───╯╰────────╯                       ┃
┃                                                                                                  ┃
┃    Flame, version 0.2.0.                                                                         ┃
┃    © Copyright 2026 Jon Pretty, Propensive OÜ.                                                   ┃
┃                                                                                                  ┃
┃    The primary distribution site is:                                                             ┃
┃                                                                                                  ┃
┃        https://propensive.dev/flame/                                                             ┃
┃                                                                                                  ┃
┃    Licensed under the Apache License, Version 2.0 (the "License"); you may not use this file     ┃
┃    except in compliance with the License. You may obtain a copy of the License at                ┃
┃                                                                                                  ┃
┃        https://www.apache.org/licenses/LICENSE-2.0                                               ┃
┃                                                                                                  ┃
┃    Unless required by applicable law or agreed to in writing,  software distributed under the    ┃
┃    License is distributed on an "AS IS" BASIS,  WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND,    ┃
┃    either express or implied. See the License for the specific language governing permissions    ┃
┃    and limitations under the License.                                                            ┃
┃                                                                                                  ┃
┗━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━┛
                                                                                                  */
package flame

import java.io as ji
import java.net as jn

import scala.caps

// `soundness.*` also re-exports an unrelated `Signal` (embarcadero's workload-grant signal), so the
// POSIX terminal signal type (whose `.Int` is SIGINT) is named explicitly to resolve the clash. It
// is `profanity.Interrupt` as of Soundness 0.64 (`Signal` was its former name).
import soundness.*
import classloaders.threadContextClassloader
import internetAccess.online
import interpreters.posixInterpreter
import logging.silentLogging
import probates.cancelProbate
import pyrocosm.{Block, Manner, TerminalFrontend, TerminalRenderer}
// `soundness.*` also exports an unrelated `Tool` (anthology's, since flame's classpath has the
// compiler driver), so Pyrocosm's tool descriptor is named explicitly: an explicit import beats
// the wildcard. Its extension methods (`standard`, `version`, `repoFile`, …) are top-level in the
// `pyrocosm` package, so each is imported by name where it is used.
import pyrocosm.{Attend, Ports, Runtimes, Tool, WebService, ambient, operands, strays}
import socketBackends.javaBaseSockets
import systems.javaBaseSystem
import temporaryDirectories.systemTemporaryDirectory
import textMetrics.wideCharacterWidthMetric
import threads.platformThreads

// Flame's user interface, in one namespace: its subcommand and its flags. The object exists so
// that each can carry its natural name (`ui.Set`, `ui.Host`) without a package-level `val`
// shadowing the Soundness export of the same name for the whole `flame` package, as `Set` would
// in everything compiled with this module.
object ui:
  val Listen = Subcommand("listen", "serve the terminal REPL over TCP, for remote clients")

  // The TCP port of a REPL server: the one `flame listen` serves on, and the one `flame --host`
  // connects to. It is `listen-port` in a config file, named for its service as every tool's
  // listener is, since plain `port` there is the web front-end's; on the command line it is
  // still `--port` or `-p`. `Ports.flameRepl` where nothing says, so that the two ends agree
  // without configuration.
  val ListenPort: Tool.PortSetting =
    Tool.port
      ( t"listenPort",
        Ports.flameRepl,
        t"the TCP port of a REPL server, to serve on or to connect to",
        List(t"port", 'p') )

  val Basic =
    Flag[Unit]("basic", false, Nil, "run a minimal, in-process, synchronous line-based REPL")

  // The settings: each is read from its flag, then the `flame.*` system property, the `FLAME_*`
  // environment variable, the project's `config.tel` and the user's, where its keyword is its
  // name (see `Workspace`).
  val Host: Setting of Text =
    Setting[Text](t"host", t"connect to a flame REPL server running on this host", List('H'))

  val Join: Setting of Text =
    Setting[Text](t"join", t"join an existing REPL session by name", List('j'))

  val Create: Setting of Text =
    Setting[Text](t"create", t"create a new REPL session with the given name", List('c'))

  val History: Setting of Text =
    Setting[Text](t"history", t"how many lines of the project's prompt history to keep (100)")

  // The MCP server: `mcp-port` is the port the daemon serves it on, from its start, where it
  // is to have one of its own.
  val McpPort: Tool.PortSetting = flame.McpServer.listening

  // The lists: on the command line, their entries are separated by `:`; in a file, each is a
  // line. A list from the command line replaces one a file configures.
  val Set: Setting of Text =
    Setting[Text](t"set", t"the compiler settings to enable on startup, as `/set` does")

  val Language: Setting of Text =
    Setting[Text](t"language", t"the language features to enable on startup, as `/language` does")

  val Classpath: Setting of Text =
    Setting[Text](t"classpath", t"the JARs and directories to load on startup, as `/classload`")

// The exit statuses of Flame's own, declared as objects (a `Status` must be an `object`, not a
// `val`: soundness#1811) so that the precise union of an `execute` block's result type documents
// them: `Status.Admissible` reifies the union, and the manpage's EXIT STATUS section is written
// from it. They are numbered from 32, since the statuses below that are Pyrocosm's, and mean the
// same in every tool: a command line which is not understood is `Tool.UsageError` (2), and a
// configuration which is not valid `Tool.Misconfigured` (17).
object SessionFailed extends Status(32, t"the session could not be opened as it was asked for")

object ServerUnreachable
extends Status(33, t"a REPL server could not be reached, or could not be started")

object TerminalFailed extends Status(34, t"the terminal could not be initialised")
object AddressInUse extends Status(35, t"the port or the socket to serve on is already in use")
object ServerFailed extends Status(36, t"the REPL server failed while it was serving")

// Retired: no command ends with it since the sessions have been the daemon's, of which there is
// one. It is kept, and not given to another meaning, as a status's number never is.
object SeveralServers
extends Status(37, t"several REPL servers are running, and the client cannot choose between them")

// How a conversation with a REPL server ends, whichever way the server was reached.
private type Conversed = Exit | TerminalFailed.type | SessionFailed.type

// Every status of Flame's own, for its suite to check (`Harness.statuses`).
val statuses: List[Status] =
  List(SessionFailed, ServerUnreachable, TerminalFailed, AddressInUse, ServerFailed, SeveralServers)

// The sessions of this daemon: one set of them, which every front-end the daemon has is in. A
// terminal REPL, `flame --basic`, a page of the web REPL and the REST API each reach the same
// `Sessions`, so a session started in one is there to be joined from another, by its name, and
// what a line defines in it is defined for them all.
//
// They are a service of the daemon's (`Tool.Service`), which it always runs, so that `flame
// about` names it and `flame quit` stops it, closing every session and the compiler each keeps
// open. It serves on no port: it is in this process that its front-ends reach it. The sessions
// are made when they are first asked for, which may be before the daemon has started the
// service, and compile against the classpath the daemon was launched with
// (`serverClassloader`). A front-end which starts a session says how it is to print
// (`Sessions#connection`); one the REST API starts prints plainly, as these do by default.
//
// Nobody waits on a `/quit` sent to these (`Sessions#awaitQuit`): it is a front-end's leave to
// go, and the daemon's own `quit` which stops them.
object FlameSessions extends Tool.Service:
  def keyword: Text = t"sessions"
  def portKeyword: Text = t"sessionsPort"
  def port: Int = 0
  override def always: Boolean = true

  private val mutex: Mutex = Mutex()

  @caps.unsafe.untrackedCaptures
  private var held: Optional[Sessions[3.9]] = Unset

  @caps.unsafe.untrackedCaptures
  private var ending: Optional[Promise[Unit]] = Unset

  // The sessions, made if this is the first they are asked for, or the first since they were
  // stopped.
  def sessions: Sessions[3.9] = mutex:
    held.or:
      given Scalac[3.9, Toolchain.Universe.Classfile] = Scalac(Nil)
      given Classloader = serverClassloader
      val made: Sessions[3.9] = Sessions(Repl.Rendering.Exhibit(ansi = false), frontend = true)
      held = made
      made

  // The names of the sessions there are, without making any.
  def names: List[Text] = mutex(held).lay(Nil)(_.names)

  // Holds the service for as long as the daemon runs it: until `stop`.
  def serve(port: Int, settings: Text => Optional[Text])(using Monitor, Probate): Unit =
    val stopped: Promise[Unit] = Promise()
    mutex { ending = stopped }
    stopped.attend()

  // Closes every session, each of which retires its compiler, and lets `serve` return.
  def stop(): Unit =
    val closing: Optional[Sessions[3.9]] = mutex:
      val last: Optional[Sessions[3.9]] = held
      held = Unset
      last

    closing.let(_.close())
    mutex(ending).let(_.offer(()))

// The web REPL as the daemon serves it, as every tool's web front-end is served: by `flame
// serve`, or when a `config.tel` in the cascade says `serve`, behind the machine's Pyrocosm hub
// at `/flame/` on the hub's origin, and on its own `port` too where it has one; and until `flame
// serve stop`, or the daemon's end. Pyrocosm's `WebService` is the serving; what Flame gives it
// is what a serving shares between its pages (`WebRepl.prepare`, once for each serving: the
// daemon's sessions, and the REST API over them, which answers what the front-end does not) and
// the opening of a page for its reader. Declared before `Flame`, which takes it: a `val` after
// it would not yet be made when `Flame` is, and Flame would have no web front-end to serve.
val FlameWeb: Tool.Web =
  WebService.prepared
    ( setup    = prepareWeb,
      fallback = (served: WebRepl.Served, request: Http.Request) => served.api(request) ):
    (served: WebRepl.Served, audience: pyrocosm.Audience) =>
      val interface: ReplInterface = served.open(audience)
      WebService.Session(interface.interface, interface.handle)

// What a serving of the web REPL shares: the daemon's sessions (`FlameSessions`).
private def prepareWeb(using Monitor, Probate): WebRepl.Served =
  WebRepl.prepare(FlameSessions.sessions, FuelHelp.here, FuelHelp.pagesHere)

// Flame as Pyrocosm's `Tool`: the name of the command and of its configuration directories
// (`.pyrocosm/flame/config.tel` in a project, `~/.config/flame/config.tel` for the user), the prose
// that opens its manpage, the web front-end the daemon can keep serving, the sessions it
// always holds, and the MCP server it always serves (`McpServer`). `Flame.standard` (in
// `Client.run`) gives flame the subcommands every Pyrocosm tool shares — `about`, `install`, `quit`
// and `--version` — ahead of flame's own dispatch. Capitalised because `flame` is the package.
val Flame: Tool =
  Tool
    ( t"flame",
      prose = t"Flame is the REPL for the Soundness ecosystem: an interactive, live-highlighted " +
        t"Scala 3 read-eval-print loop. It runs in the terminal, or in a browser through " +
        t"its web front-end, and a session is the same one in both.",
      web      = FlameWeb,
      services = List(FlameSessions, flame.McpServer.service) )

// One flag per `/set`/`/language` setting, so every setting is enabled by name —
// `flame --experimental --captureChecking`. Derived from the single list in `Repl.settings`, so the
// flags, the REPL's own commands and their completions cannot drift apart: a setting added there is
// a `--flag` here for free, and this is the ONLY way to set one from the command line.
val settingFlags: List[(Repl.Setting, Flag of Unit)] =
  Repl.settings.map: setting => (setting, Flag[Unit](setting.name, false, Nil, setting.description))

// The settings named by their own flags (`--experimental`, `--feature`, …).
//
// EVERY flag is read, not just until one matches: reading a flag is what registers it with
// Exoskeleton (`Flag#apply` calls `cli.register`), and registration is the only way it reaches the
// completion output. A read placed behind a condition — or inside `execute`, whose block does not
// run at all in completion mode — silently costs that flag its tab-completion.
private def flaggedSettings(using Cli, Interpreter): List[Repl.Setting] =
  settingFlags.filter { (_, flag) => flag().present }.map: (setting, _) => setting

// The commands to run on startup: the `/set`/`/language` settings named by flags or configured
// (see `Workspace`), then a `/classload` per classpath entry. Compiler settings are applied FIRST,
// so `--experimental` unlocks the experimental `--language` features named alongside it —
// `/language captureChecking` is rejected until `/set experimental` has run — and the classpath
// last, once the compiler is configured. A flag which names a setting replaces the configured
// list of its kind (`Workspace.chosen`), and a setting named twice is applied once.
private def startupCommands(flagged: List[Repl.Setting], workspace: Workspace.Config): List[Text] =
  def named(kind: Repl.Kind): List[Text] = flagged.filter(_.kind == kind).map(_.name)

  val sets: List[Text] =
    Workspace.chosen(named(Repl.Kind.Set), workspace.sets).map: name => t"/set $name"

  val languages: List[Text] =
    Workspace.chosen(named(Repl.Kind.Language), workspace.languages).map: name => t"/language $name"

  val classpath: List[Text] = workspace.classpath.map: entry => t"/classload $entry"

  sets + languages + classpath

// How a launch chooses its session: create a fresh one under a made-up name (the default, when
// neither flag is given), JOIN a named existing one (`--join`), or CREATE a named new one
// (`--create`). `Invalid` carries the message for a misuse — both flags at once, or a flag with no
// name — and its code, caught before any connection is attempted; `filed` is whether it is the
// configuration file which is at fault, and not the command line.
enum SessionIntent:
  case Default
  case Join(name: Text)
  case Create(name: Text)
  case Invalid(bolt: fulminate.Bolt, message: Text, filed: Boolean)

  // The requested name, for a failure message; empty for `Default`/`Invalid`.
  def requestedName: Text = this match
    case SessionIntent.Join(name)   => name
    case SessionIntent.Create(name) => name
    case _                          => t""

// Whether a flag TOKEN appears in the raw arguments, in any spelling — `--long`, `--long=value`,
// `-s`, or a short flag with an attached value (`-sVALUE`). Used to detect a flag given WITHOUT a
// value, which the parsed operand alone cannot distinguish from an absent flag.
private def flagGiven(arguments: List[Argument], long: Text, short: Char): Boolean =
  arguments.exists: (argument: Argument) =>
    val text: Text = argument()
    text == long || text.starts(t"$long=") || text == t"-$short" ||
      (text.starts(t"-$short") && !text.starts(t"--"))

// Resolves the session intent from the `join` and `create` settings, each as the cascade gives
// it, with where it was written. A flag wins: given `--join`, a configured `create` is not
// consulted, and likewise the other way. A flag present without a name, or both flags at once,
// is `Invalid`. With neither flag, the setting written nearer the invocation wins (a variable's
// over the project's file, and that over the user's), and one source which names both a session
// to join and one to create is `Invalid`, exactly as passing both flags is.
def sessionIntent
  ( arguments: List[Argument],
    join:      Optional[Tool.Sourced[Text]],
    create:    Optional[Tool.Sourced[Text]] )
:   SessionIntent =

  // A setting reads its flag only once its operand PARSES, so a bare `--join` with no name would
  // look absent and silently fall through to what is configured. Presence is therefore read
  // from the raw arguments — the flag TOKEN in any of its forms — and the name from the
  // invocation's own value, so a flag with no name is a caught error.
  val joinGiven:   Boolean = flagGiven(arguments, t"--join", 'j')
  val createGiven: Boolean = flagGiven(arguments, t"--create", 'c')

  def invoked(setting: Optional[Tool.Sourced[Text]]): Optional[Text] = setting.let: setting =>
    if setting.origin == Tool.Origin.Invocation then setting.value else Unset

  // Each misuse is a variant of the client's first error.
  def invalid(variant: Int, message: Text, filed: Boolean = false): SessionIntent =
    SessionIntent.Invalid(FlameBolts(FlameBolts.client, 1, variant), message, filed)

  val both: SessionIntent = invalid(1, t"Specify only one of --join and --create")

  if joinGiven && createGiven then both
  else if joinGiven then
    invoked(join).lay(invalid(2, t"--join requires a session name"))(SessionIntent.Join(_))
  else if createGiven then
    val missing: SessionIntent = invalid(3, t"--create requires a session name")
    invoked(create).lay(missing)(SessionIntent.Create(_))
  else
    join.lay(create.lay(SessionIntent.Default) { create => SessionIntent.Create(create.value) }):
      join =>
        create.lay(SessionIntent.Join(join.value)): create =>
          val same: Boolean = join.origin == create.origin
          val message: Text = t"config.tel names both a join and a create session"

          if same && join.origin == Tool.Origin.Invocation then both
          else if same then invalid(4, message, filed = true)
          else if join.origin.ordinal < create.origin.ordinal then SessionIntent.Join(join.value)
          else SessionIntent.Create(create.value)

// What a launch of the terminal REPL asks for: every flag and setting it takes, read once, with
// the options it does not take (`strays`) and whether it was given an operand, which it has none
// of (`extra`); either makes the command line one which is not understood. `unread` is a
// configuration file which is there and is not TEL (see `Workspace`). `terse` is the flag every
// tool has for a report in plain lines, which `--basic` prints its replies as.
private case class Launch
  ( basic:    Boolean,
    terse:    Boolean,
    host:     Optional[Text],
    port:     Tool.Ported,
    intent:   SessionIntent,
    settings: List[Text],
    history:  Workspace.HistoryConfig,
    unread:   Optional[Text],
    strays:   List[Text],
    extra:    Boolean ):

  def mistaken: Boolean = !strays.nil || extra

// How the terminal REPL is launched with options, for a command line which is not understood.
private val launchSynopsis: Text =
  t"flame [--basic [--terse]] [--host <host>] [--port <port>] " +
    t"[--join <name> | --create <name>] [--<setting>...]"

// Whether a command line is the REPL's: bare, or led by a flag, which belongs to the bare action.
private def replInvoked(arguments: List[Argument]): Boolean =
  arguments.head.lay(true): (argument: Argument) => argument().starts(t"-")

// EVERY flag and setting a launch accepts is read here, unconditionally and before any
// `ambient`, so that all of them register and are offered together for `flame --<TAB>`. Reading
// them lazily — at the point each is needed — would register only those on the branch actually
// taken, and reading them inside `ambient` would register none of them at all. The settings are
// read from the INVOCATION's working directory and environment (each daemon client has its
// own), never the daemon process's.
//
// `--join`'s operand completes to the names of the daemon's sessions, so `flame --join <TAB>`
// (or `--join=<TAB>`) offers the sessions that can be joined. The suggestions are gathered
// LAZILY, only when a completion lands on the operand; the `Discoverable` closes over nothing
// tracked.
//
// `--version` and `--help` are accepted, since `Flame.standard` reads them where a flag leads the
// line, as are the settings of the daemon's services; any other option is a stray.
private def launch(arguments: List[Argument])
  ( using cli: Cli, interpreter: Interpreter, environment: Environment, configurator: Configurator )
:   Launch =

  val sessions: Text is Discoverable = (_, _) => FlameSessions.names.map(Suggestion(_))
  val directory: Text = cli.workingDirectory.directory()
  val workspace: Workspace.Config = Workspace.config(directory, sessions)

  val settings: List[Text]    = startupCommands(flaggedSettings, workspace)
  val basic:    Boolean       = ui.Basic().present
  val terse:    Boolean       = Tool.terse
  val port:     Tool.Ported   = Flame.port(ui.ListenPort)
  val intent:   SessionIntent = sessionIntent(arguments, workspace.join, workspace.create)

  val listen: Setting of Text = ui.ListenPort.setting

  val own: List[Flag | Setting] =
    List(ui.Host, listen, ui.Join, ui.Create, ui.History, ui.Set, ui.Language, ui.Classpath)

  val services: List[Flag | Setting] = Flame.serviceSettings

  val standard: List[Flag | Setting] =
    List(ui.Basic, Tool.ui.Terse, Tool.ui.Version, Tool.ui.HelpFlag)

  val named: List[Flag | Setting] = settingFlags.map(_(1))
  val valued: List[Flag | Setting] = own + services
  val accepted: List[Flag | Setting] = valued + standard + named

  Launch
    ( basic,
      terse,
      workspace.host,
      port,
      intent,
      settings,
      workspace.history,
      workspace.unread,
      arguments.strays(accepted),
      !arguments.operands(valued).nil )

// The client's command dispatch. The `@main` entry point and burdock's `externalize` wrapper live
// alone in the `launcher` module (`src/launcher/flame_launcher.scala`), which depends on this
// module (and `core`/`web`) as PUBLISHED Maven artifacts — so `externalize` records their Central
// jar hashes and the repackager turns them into on-demand `Burdock-Require` downloads instead of
// inlining them.
//
// `Flame.standard` handles the standard subcommands (`about`, `help`, `install`, `quit`) and
// `--version` first, launches the web front-end once per daemon if a `config.tel` asks for it,
// and falls through to flame's own dispatch otherwise. The `Configurator` it provides is the
// cascade flame's `Setting`s are read through (`launch`, `Workspace.config`).
// In an object, for its `uses` clause: `cli` supervises under the global `threads`, and watches
// its state files with the default `Watcher`, and both are capabilities a definition at the top
// level may not reach undeclared.
object Client uses parasite.threads, surveillance.Watcher:
  // What ends an invocation which a failure escaped: reported, with its code, on standard error,
  // and `Tool.Crashed`. Declared before the executive, which takes it.
  given Backstop = Flame.backstop

  // The executive supervises under the global `threads`, which its type records, while `cli`
  // takes a pure one; `Client` declares that use itself, so the capture is vouched away here.
  given executive: exoskeleton.executives.CompletionsExecutive =
    caps.unsafe.unsafeAssumePure(executives.completionsExecutive)

  def run(): Unit =
    cli:
      Flame.standard:
        // This invocation's directory and environment, reported to the session (see `ReplContext`).
        val context: ClientContext =
          ClientContext
            ( summon[Cli].workingDirectory.directory(), environmentPairs(summon[Cli].environment) )

        arguments match
          // `flame`, and `flame -<flag>…` — the terminal REPL, in the daemon's sessions
          // (`FlameSessions`), with whatever its configuration asks for: `--join NAME`
          // joins a session, `--host HOST` (with optional `--port`) connects to a remote server
          // (`flame listen`), and the settings flags enable settings on startup. This case fires
          // only for a bare command line, or when the first token is a FLAG, which cannot be a
          // subcommand: a leading flag belongs to the bare action, the REPL.
          //
          // It is matched FIRST so that, when the word being completed is a flag, the subcommand
          // patterns below are never evaluated. Matching a `Subcommand` also SUGGESTS it, and a
          // suggestion at the cursor takes precedence over the flag list (`Completion`'s
          // `cursorSuggestions` wins over `flagSuggestions`) — so trying the subcommands first left
          // `flame --exp<TAB>` offering `serve`/`listen`/`install` and no flags at all. Ordering
          // costs nothing at run time: a subcommand never begins with `-`, so no invocation changes
          // meaning.
          case _ if replInvoked(arguments) =>
            val asked: Launch = launch(arguments)
            ambient(begin(asked, context))

          // `flame listen [--port N | -p N]` — a REPL server bound to a TCP port (not a per-process
          // UNIX socket), so a `flame --host` client on another machine can reach its sessions.
          // The port is `--port`, else `listen-port` as the cascade gives it, else
          // `Ports.flameRepl`. Any other option, or an operand, is a command line which is not
          // understood, and so is a port which is not one.
          case ui.Listen() :: rest =>
            val port: Tool.Ported = Flame.port(ui.ListenPort)
            val accepted: List[Flag | Setting] = List(ui.ListenPort.setting)
            val strays: List[Text] = rest.strays(accepted)
            val extra: Boolean = !rest.operands(accepted).nil
            ambient(listen(port, strays, extra))

          // Any other first word is a subcommand Flame does not have: its usage, on standard
          // error, as a command line which is not understood. It is `begin`'s to say, with no
          // launch to begin, so that this arm, which is the one the help tree's probe of the
          // root takes, has the statuses of the bare action for the manpage to list.
          case _ =>
            ambient(begin(Unset, context))

// How a launch of the terminal REPL ends: every status of the bare action, which is what the
// EXIT STATUS section of the manpage lists for `flame` itself.
private type Launched =
  Conversed | Tool.UsageError.type | Tool.Misconfigured.type | ServerUnreachable.type |
    Tool.Aborted.type

// Begins what a command line which is the REPL's asks for (`launch`), or refuses it; with no
// launch, the command line began with a word which is no subcommand, and Flame's usage is the
// answer.
//
// An option the REPL does not take, or an operand, of which it takes none, is a command line
// which is not understood, and a configuration file which is not TEL a configuration which is
// not valid: no session is started for either. One body, and so one `ambient`, for every way a
// launch can end: the statuses the manpage lists are those of the type it returns.
private def begin(asked: Optional[Launch], context: ClientContext)
  ( using Cli, Stdio, Monitor, Probate, Console, Environment, System, Resident )
:   Launched =

  asked.lay[Launched](Flame.usage(List(ui.Listen))): asked =>
    if asked.mistaken then Flame.misuse(launchSynopsis, asked.strays)
    else asked.unread.lay[Launched](start(asked, context))(unreadable(_))

// A launch with a session to open, in the daemon's sessions or on another host's server. A
// misuse of `--join` and `--create` is refused before anything is opened, whichever front-end
// was asked for. `flame --basic`, the line-based REPL with no TUI, is checked before `--host`,
// so it never falls through to a remote connection; the port matters only to a connection to
// another host, and one which is not a port is refused there, in place of connecting to one
// nobody chose.
private def start(asked: Launch, context: ClientContext)
  ( using Cli, Stdio, Monitor, Probate, Console, Environment, System, Resident )
:   Launched =

  asked.intent match
    case SessionIntent.Invalid(bolt, message, filed) =>
      if filed then misconfigured(bolt, message) else sessionArgError(bolt, message)

    case intent =>
      if asked.basic then basicRepl(intent, asked.settings, asked.terse) else asked.host match
        case host: Text => asked.port.number match
          case port: Int =>
            connectRemote(host, port, intent, asked.settings, asked.history, context)

          case _ =>
            Flame.misported(asked.port)

        case _ =>
          converseLocal(intent, asked.settings, asked.history, context)

// `flame listen`: any option but the port, or an operand, is a command line which is not
// understood, and so is a port which is not one.
private def listen(port: Tool.Ported, strays: List[Text], extra: Boolean)
  ( using Stdio, Monitor, Probate, System, Environment )
:   Exit | Tool.UsageError.type | Tool.Misconfigured.type | AddressInUse.type | ServerFailed.type =

  if !strays.nil || extra then Flame.misuse(t"flame listen [--port <port>]", strays)
  else port.number match
    case number: Int => serve(number)
    case _           => Flame.misported(port)

// Runs a REPL server on the given TCP port and blocks until interrupted.
private def serve(portNumber: Int)(using Stdio, Monitor, Probate, System, Environment)
:   Exit | Tool.UsageError.type | AddressInUse.type | ServerFailed.type =

  given Scalac[3.9, Toolchain.Universe.Classfile] = Scalac(Nil)
  given Classloader = serverClassloader

  safely(urticose.Port[Tcp](portNumber)).lay(invalidPort(portNumber)): port =>
    recover:
      case error: Bind.Error =>
        report(FlameBolts(FlameBolts.client, 2, 1).carrying(error.bolt))
          ( t"Port $portNumber is unavailable" )

        AddressInUse

      case error: Error =>
        report(FlameBolts(FlameBolts.client, 2, 2).carrying(error.bolt))(t"${error.message}")
        ServerFailed

    . protect:
        val switches: Repl.Switches = Repl.Switches.of(summon[Environment])
        val sessions = Sessions(Repl.Rendering.Exhibit(ansi = true), frontend = true, switches)
        val service  = sessions.serve(port)
        Out.println(t"Serving a REPL on port $portNumber (Ctrl+C or /quit to stop)")
        sessions.awaitQuit()
        service.stop()
        Exit.Ok

// `flame --basic`: a minimal, synchronous, line-based REPL in one of the daemon's sessions — no
// line editor, no completion, no async. It reads one line at a time from the (daemon-forwarded)
// stdin, accumulating lines while the buffer is still a syntactically-incomplete prefix (so a
// multi-line definition can be entered — the `| ` continuation prompt), then evaluates each
// complete submission with `Repl.react` (which is inherently synchronous) and prints
// the reply's blocks, the same the terminal front-end shows below a line, as every tool prints a
// report (`replied`). `--set`/`--language` startup settings are applied first; `/quit` (or Ctrl+D
// / EOF) ends the session. `async` has no effect here (every submission runs synchronously), so
// `/set async` is intercepted with a short notice.
//
// The session is one of the daemon's (`FlameSessions`), which the terminal and web REPLs are in
// too: `--join` names one to join, and `--create` one to start, as for the terminal REPL, and
// with neither it is a session of this invocation's own, which is closed when it ends. One
// which cannot be opened as it was asked for is a failure, before any line is read.
//
// An interrupt (Ctrl+C, or the signal) ends the session too, as it ends any command: the line
// which is running is asked to stop, no more input is waited for, and the status is that of a
// command which was interrupted (`Tool.Aborted`, 130).
private def basicRepl(intent: SessionIntent, settings: List[Text], terse: Boolean)
  ( using Cli, Stdio, Monitor, Probate, System, Resident, Environment )
:   Exit | Tool.Aborted.type | SessionFailed.type =

  // The developer switches are this invocation's (`Repl.Switches`), not the daemon's. What a
  // line prints keeps its escape sequences where the streams it is printed through take them,
  // which `ambient` has settled: not where the output is not a terminal, or `NO_COLOR` is set.
  // Both are a session's which this invocation starts; one it joins is as its maker made it.
  val switches: Repl.Switches = Repl.Switches.of(summon[Environment])
  val rendering: Repl.Rendering = Repl.Rendering.Exhibit(summon[Stdio].termcap.ansi)
  val sessions: Sessions[3.9] = FlameSessions.sessions

  // This invocation's connection to the sessions, which nothing is pushed through: it is what
  // counts the invocation as being on its session, and what closes the session when the
  // invocation ends, if it was started for it and nobody else has joined.
  val connection: sessions.Connection = sessions.connection(_ => (), rendering, switches)

  // Why the session could not be opened as it was asked for, if it could not.
  def refused(reply: Optional[Repl.Reply]): Optional[(fulminate.Bolt, Text)] = reply match
    case Repl.Reply.Session(_, _, _, Repl.SessionOutcome.Missing) =>
      (FlameBolts(FlameBolts.core, 2, 1), Repl.messages.noSession(intent.requestedName))

    case Repl.Reply.Session(_, _, _, Repl.SessionOutcome.Exists) =>
      (FlameBolts(FlameBolts.core, 2, 2), Repl.messages.sessionExists(intent.requestedName))

    case Repl.Reply.Session(_, _, _, Repl.SessionOutcome.Taken) =>
      (FlameBolts(FlameBolts.core, 2, 3), Repl.messages.nameTaken(intent.requestedName))

    case _ =>
      Unset

  try
    val refusal: Optional[(fulminate.Bolt, Text)] = intent match
      case SessionIntent.Join(name)   => refused(connection.respond(Repl.Request.Join(0, name)))
      case SessionIntent.Create(name) => refused(connection.respond(Repl.Request.Create(0, name)))
      case _                          => Unset

    refusal.let: (bolt: fulminate.Bolt, message: Text) =>
      report(bolt)(message)
      SessionFailed

    . or:
        val name: Text = connection.currentName

        sessions.session(name).lay[Exit | Tool.Aborted.type | SessionFailed.type](SessionFailed):
          (repl: Repl[3.9]) => basicLoop(repl, name, settings, terse)

  finally connection.close()

// The loop of `flame --basic`, in the session `repl`, whose name is `name`.
private def basicLoop(repl: Repl[3.9], name: Text, settings: List[Text], terse: Boolean)
  ( using Cli, Stdio, Monitor, Probate, System, Resident, Environment )
:   Exit | Tool.Aborted.type =

  // A `BufferedReader` over the `Stdio`'s own input: turbulence reads bytes and characters, but
  // has no line-at-a-time reader, and this mode's whole input model is one line per prompt.
  val reader: ji.BufferedReader = ji.BufferedReader(ji.InputStreamReader(summon[Stdio].in, "UTF-8"))
  var id:     Int              = 0
  var buffer: Text             = t""

  // The interrupt, watched for (`Attend.watch`). What it is told is done on the thread which
  // delivers the signal, and is no more than saying so: to the line which is running, if one
  // is, and to the wait for the next line of input, which the loop below is otherwise held in
  // until the input ends. Vouched pure: the session and the wait both outlive the invocation's
  // interest in the signal.
  val waiting: Atomic.Ref[Optional[Promise[Unit]]] = Atomic.Ref.vacant[Promise[Unit]]

  val interrupted: () -> Unit = caps.unsafe.unsafeAssumePure: () =>
    repl.interrupt()
    waiting().let(_.offer(()))

  val watch: Attend.Watch = Attend.watch(interrupted)

  // The next line of the input, or nothing: at its end, or because the interrupt came first,
  // which the watch says. The line is read on a task of its own, since reading blocks until
  // there is a line, and the interrupt could not otherwise end the wait.
  def next(): Optional[Text] =
    val settled: Promise[Unit] = Promise()
    val line: Atomic.Ref[Optional[Text]] = Atomic.Ref.vacant[Text]
    waiting() = settled

    async:
      line() = Optional(reader.readLine()).let(_.tt)
      settled.offer(())

    // An interrupt which came before the wait was there to be told of it.
    if watch.interrupted then settled.offer(())
    settled.attend()
    line()

  // `Out.print` writes through a non-auto-flushing `PrintStream`, so flush after a prompt to be
  // sure it reaches the terminal before `readLine` blocks.
  def prompt(text: Text): Unit =
    Out.print(text)
    summon[Stdio].out.flush()

  // How a reply is printed: richly at a terminal, and in plain lines where the output is not
  // one, or `--terse` asks (`Manner.detect`).
  val manner: Manner = Manner.detect(terse)

  def submit(code: Text): Unit =
    id += 1
    replied(repl.react(id, code), manner)

  // Ask the Ethereal launcher for a COOKED (canonical) terminal for the whole session, so the
  // terminal driver itself provides character echo and line editing (Backspace, kill-line, …) — the
  // launcher otherwise raw-modes a terminal stdin to forward keypresses to an interactive TUI,
  // which left `--basic` with no echo (Soundness #1648/#1651). A no-op for a pipe, and harmless
  // against a launcher too old to offer the control channel (it just stays in raw mode as before).
  summon[Resident].cooked:
    // Apply the `--set`/`--language` startup settings, so each confirmation prints before the
    // first prompt.
    settings.each(submit)
    Out.println(Repl.messages.session(name))

    var running: Boolean = true

    while running && !watch.interrupted do
      prompt(if buffer == t"" then t"> " else t"| ")

      next() match
        case text: Text =>
          if buffer == t"" && text.trim == t"/quit" then running = false
          else if buffer == t"" && text.trim == t"/set async" then
            Out.println(t"Async mode is not available in --basic")
          else
            val code: Text = if buffer == t"" then text else t"$buffer\n$text"

            // A `/`-command (at the start of a submission) is a REPL command, not Scala, so it
            // always submits — never run it through the Scala-incompleteness check (which would
            // treat e.g. `/classpath` as an incomplete prefix). Otherwise keep accumulating while
            // the code is an incomplete prefix; a complete line runs, and a malformed one also
            // submits (surfacing its compiler error), matching the terminal front-end's Enter
            // semantics.
            val command: Boolean = buffer == t"" && text.starts(t"/")

            if !command && Repl.incomplete(code) then buffer = code else
              buffer = t""
              submit(code)

        // There is no line at the end of the input (Ctrl+D or a closed pipe), nor once the
        // interrupt has come: end the session on a fresh line.
        case _ =>
          Out.println()
          running = false

  watch.outcome[Exit | Tool.Aborted.type](Exit.Ok)

// Prints a reply of the `--basic` mode: its blocks, as every tool prints a report
// (`Tool#report`), which is richly, in Flame's colours, at a terminal, and plainly, a line for
// each diagnostic, in a terse manner; with the compiler's diagnostics on standard error, and
// everything else (the result, a stack trace, what the engine says) on standard output. What the
// line itself printed is not a report's: it is passed on as it was written, to the stream it
// was written to. A reply which is only a failure to answer has no blocks, and is its message.
private def replied(reply: Repl.Reply, manner: Manner)(using Stdio, Environment): Unit =
  // What a renderer draws with, as every tool has it, the gauges in the theme's colours.
  import pyrocosm.standardRendering.{gaugePalette, tableStyle}
  given theme: pyrocosm.TerminalTheme = FlameTheme
  val renderer: TerminalRenderer = TerminalRenderer(theme)

  // The blocks between one run of the line's output and the next are reported together,
  // in their order.
  def report(blocks: List[Block]): Unit =
    if !blocks.nil then Flame.report(blocks.reverse, manner, renderer)

  reply match
    case Repl.Reply.Failed(_, message) => Err.println(message)

    case reply =>
      val last: List[Block] = Blocks.of(reply).fold(Nil: List[Block]): (held, block) =>
        block match
          case Block.Output(text, error, _) =>
            report(held)
            if error then Err.print(text) else Out.print(text)
            Nil

          case block =>
            block :: held

      report(last)

// Builds the classloader the REPL compiles against inside the Ethereal daemon.
//
// Under the Burdock launcher the daemon runs with a bootstrap `URLClassLoader`
// (the thread-context loader) whose entries are this executable plus the
// externalized dependency jars — the scala library, the compiler, the soundness
// modules — fetched into `~/.cache/burdock`. dotc needs all of them on its compile
// classpath. The fetched jars already carry `.jar` paths it can read, but the
// executable entry is a shebang-prefixed file with no `.jar` suffix that dotc
// refuses to read (a `ZipFile` still reads the appended archive past the shebang),
// so we symlink it to a `.jar` path and substitute the symlink for it.
//
// We hand the REPL a *parent-first* `URLClassLoader` over [symlink ++ fetched jars]
// with the bootstrap loader as parent: the jars land on dotc's compile classpath,
// while parent-first delegation keeps runtime classes (notably `ReplBridge`, whose
// session registry must be shared) identical to the daemon's. Outside the daemon
// (e.g. `ethereal.script` unset, or a non-`URLClassLoader` launcher) we fall back
// to the thread-context loader.
private def serverClassloader(using System): Classloader =
  // The entries the process was loaded from, the executable's `.jar` link first (`Runtimes`),
  // as URLs; a non-URL launcher, or no executable, falls back to the thread-context loader.
  try
    val urls: List[jn.URL] = Runtimes.compilable().map: entry => ji.File(entry.s).toURI.nn.toURL.nn

    if urls.nil then threadContextClassloader else
      val entries: scala.Array[jn.URL | Null] = urls.stdlib.toArray
      new Classloader(jn.URLClassLoader(entries, threadContextClassloader.java))
  catch case _: Throwable => threadContextClassloader

// Says what is wrong as every tool does (`Tool#complain`): on standard error, Flame's name, the
// label of the failure's bolt code, and its message.
private def report(bolt: fulminate.Bolt)(message: Text)(using Stdio): Unit =
  Flame.complain(bolt, message)

private def invalidPort(portNumber: Int)(using Stdio): Tool.UsageError.type =
  report(FlameBolts(FlameBolts.client, 3, 1))(t"$portNumber is not a valid TCP port")
  Tool.UsageError

private def missingHost(using Stdio): Tool.UsageError.type =
  report(FlameBolts(FlameBolts.client, 3, 2))
    ( t"The --host flag needs the hostname of a flame server to connect to" )

  Tool.UsageError

private def invalidHost(host: Text)(using Stdio): Tool.UsageError.type =
  report(FlameBolts(FlameBolts.client, 3, 3))(t"'$host' is not a valid hostname")
  Tool.UsageError

private def unreachableRemote(host: Text, portNumber: Int)(using Stdio): ServerUnreachable.type =
  report(FlameBolts(FlameBolts.client, 4, 1))(t"Could not connect to $host:$portNumber")
  ServerUnreachable

// Runs `body` over a fresh TCP connection to `endpoint` — always closing it afterwards —
// or returns `Unset` if the connection is refused. `Connectable.tcpEndpoint` is honestly tracked
// (`^{online, caps.any}`), and its `caps.any` cannot flow into the fresh capture variable the
// `duplex` loan introduces. The loan confines the connection to `body`, so a pure connectable is
// sound here: seal it for this call. A connection refused raises `Socket.Error`.
private def connect[result](endpoint: Endpoint[Tcp.Port])(body: Duplex => result)
:   Optional[result] =

  given (Endpoint[Tcp.Port] is Connectable) = caps.unsafe.unsafeAssumePure(Connectable.tcpEndpoint)

  recover:
    case _: Socket.Error => Unset

  . protect:
    try endpoint.duplex(body) catch case _: ji.IOException => Unset

// Reports a misuse of `--join`/`--create` (both at once, or a flag with no name) and fails, without
// attempting any connection.
private def sessionArgError(bolt: fulminate.Bolt, message: Text)(using Stdio)
:   Tool.UsageError.type =

  report(bolt)(message)
  Tool.UsageError

// A configuration file which is there, and is not a TEL document: nothing it was to say would
// be done, so the launch is refused, where it was once made as though there were no file.
private def unreadable(file: Text)(using Stdio): Tool.Misconfigured.type =
  report(FlameBolts(FlameBolts.client, 7))(t"$file could not be read as a TEL document")
  Tool.Misconfigured

// The same of a configuration which is at fault (a file naming both a session to join and one to
// create), which no command line could put right.
private def misconfigured(bolt: fulminate.Bolt, message: Text)(using Stdio)
:   Tool.Misconfigured.type =

  report(bolt)(message)
  Tool.Misconfigured

// What this client reports to the server for the session's ambient contextual values (see
// `ReplContext`): the invocation's working directory and its environment.
private case class ClientContext(workingDirectory: Text, environment: List[Repl.Pair])

// The invocation's environment as pairs: every variable, where the environment can enumerate
// them, as the one Ethereal hands over for the client can. One which cannot reports nothing, and
// the server then falls back to the daemon's own environment.
private def environmentPairs(environment: Environment): List[Repl.Pair] =
  environment.entries.lay(Nil): entries =>
    entries.to[List].map { (key, value) => Repl.Pair(key, value) }

// The terminal REPL in the daemon's sessions (`FlameSessions`): its engine is a connection to
// them in this process, as a page's is, so a session it starts or joins is one a page, the REST
// API and `flame --basic` can be in too. A session it starts prints in colour, and under this
// invocation's developer switches (`Repl.Switches`), not the daemon's.
private def converseLocal
  ( intent:  SessionIntent,
    initial: List[Text],
    history: Workspace.HistoryConfig,
    context: ClientContext )
  ( using Stdio, Monitor, Probate, Console, Environment, System )
:   Conversed =

  val switches: Repl.Switches = Repl.Switches.of(summon[Environment])
  val rendering: Repl.Rendering = Repl.Rendering.Exhibit(ansi = true)

  val engine: LocalEngine =
    caps.unsafe.unsafeAssumePure(LocalEngine(FlameSessions.sessions, rendering, switches))

  // Nothing of the engine's needs starting, and nothing but the user ends the conversation.
  converse(intent, initial, history, context)(engine)(_ => ())

// Connects the terminal REPL to a flame server on another host over TCP (`flame --host HOST [--port
// N]`, reaching a server started with `flame listen`), optionally joining a named session with
// `-s`/`--session`. The engine differs from `converseLocal`'s (a socket to the server rather
// than a connection in this process), but the conversation (`converse`) is the same one, so a
// remote session behaves exactly like a local one.
private def connectRemote
  ( host:       Optional[Text],
    portNumber: Int,
    intent:     SessionIntent,
    initial:    List[Text],
    history:    Workspace.HistoryConfig,
    context:    ClientContext )
  ( using Stdio, Monitor, Probate, Console, Environment, System )
:   Conversed | ServerUnreachable.type | Tool.UsageError.type =

  host.lay(missingHost): hostText =>
    safely(urticose.Port[Tcp](portNumber)).lay(invalidPort(portNumber)): port =>
      recover:
        case Hostname.Error(_, _) => invalidHost(hostText)

      . protect:
          val endpoint: Endpoint[Tcp.Port] = hostText.as[Hostname] on port

          connect(endpoint)(conversing(intent, initial, history, context)(_))
          . or(unreachableRemote(hostText, portNumber))

// The conversation with a server at the other end of `duplex`: its engine is the socket, whose
// reader is started once the interface is there to be told, and which leaves the front-end when
// the server closes the stream.
private def conversing
  ( intent:  SessionIntent,
    initial: List[Text],
    history: Workspace.HistoryConfig,
    context: ClientContext )
  ( duplex: Duplex )
  ( using Stdio, Monitor, Probate, Console, Environment )
:   Conversed =

  val engine: SocketEngine = caps.unsafe.unsafeAssumePure(SocketEngine(duplex))
  converse(intent, initial, history, context)(engine)(engine.start(_))

// The terminal conversation: the REPL interface on Pyrocosm's inline terminal frontend, driven
// by `engine`, which `begin` starts, if it needs starting, with what leaves the front-end.
// Ctrl+C/Ctrl+D leave the session; `/quit` stops the server first, where the engine is a socket
// to one, and is no more than leaving in the daemon's own sessions.
private def converse
  ( intent:        SessionIntent,
    initial:       List[Text],
    historyConfig: Workspace.HistoryConfig,
    context:       ClientContext )
  ( engine: Engine )
  ( begin: (() -> Unit) => Unit )
  ( using Stdio, Monitor, Probate, Console, Environment )
:   Conversed =

  // The kitty keyboard protocol makes the terminal report Shift+Enter distinctly, so the
  // editor can submit on it.
  import terminalFeatures.kittyKeyboardFeature
  import tableStyles.thickTableStyle

  // The gauges are drawn in the theme's own colours.
  given Gaugeable.Palette = FlameTheme.gaugePalette

  // The inline block renders relative to the cursor, so each prompt appears where output has
  // flowed to, right after the previous result, and never docks to a screen edge.
  given Tui.Block.Anchoring = Tui.Block.Anchoring.Flow

  // The persisted prompt history (see `flame.History.open`): the most recent `limit` entries,
  // from the history the project kept in its repository where this is the first session since.
  val loaded: List[Text] = historyConfig.file.lay(Nil: List[Text]): file =>
    flame.History.open(file, historyConfig.limit, historyConfig.former)

  recover:
    case error: Terminal.Error =>
      report(FlameBolts(FlameBolts.client, 6).carrying(error.bolt))
        ( t"The terminal could not be initialised" )

      TerminalFailed

  . protect:
      val frontend: TerminalFrontend =
        caps.unsafe.unsafeAssumePure(TerminalFrontend(Tui.Occupancy.Inline, FlameTheme))

      val options: ReplInterface.Options =
        ReplInterface.Options
          ( session = intent match
              case SessionIntent.Join(name)   => ReplInterface.Session.Join(name)
              case SessionIntent.Create(name) => ReplInterface.Session.Create(name)
              case _                          => ReplInterface.Session.Default,
            context = (context.workingDirectory, context.environment),
            commands = initial,
            history = loaded,
            historyLimit = historyConfig.limit,
            persist = { (line: Text) => historyConfig.file.let(flame.History.append(_, line)) },
            leave = () => frontend.stop(),
            help = FuelHelp.of(context.workingDirectory) )

      val interface: ReplInterface = caps.unsafe.unsafeAssumePure(ReplInterface(engine, options))
      begin(() => frontend.stop())
      interface.start()
      frontend.run(interface.interface)(interface.handle)
      engine.close()

      // The failure itself was shown where the session would have been (`ReplInterface`).
      interface.failure.lay[Conversed](Exit.Ok): (message: Text) => SessionFailed
