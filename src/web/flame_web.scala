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

import scala.caps

import pyrocosm.{Block, Inline, Manner, Reports, TerminalRenderer}
import soundness.*
import codepages.utf8Codepage
import formatting.compactJsonFormatting
import logging.silentLogging
import probates.awaitProbate
import systems.javaBaseSystem

// The web front-end for the Flame REPL: Pyrocosm's `WebFrontend` showing the same
// `ReplInterface` the terminal shows, with a `LocalEngine` calling the daemon's sessions, as
// the terminal's does. Every keystroke reaches `ReplInterface` as an `Edited` event carrying
// the browser's version of the text; it decorates the field at once with the fast lexer
// (`Repl.tokenize`, no compiler) and the parser's verdict on whether the line is complete, and
// Pyrocosm's script paints the browser's editor from that, rebased through whatever has been
// typed since. Submitting a line runs it through the same typechecked engine (`Repl.react`) as
// the socket client, and the result joins the transcript.

// The JSON REST API's request/response bodies (served alongside the browser UI and WebSocket — see
// the `/api/…` routes in `restApi`). Flat case classes, so jacinta derives their JSON codecs
// automatically.
case class ApiEval(code: Text)                        // POST body for `/api/sessions/{name}/eval`
case class ApiComplete(code: Text, offset: Int)  // POST body for `/api/sessions/{name}/complete`
// One completion candidate; `info` is Fuel's line about it, empty when it has none.
case class ApiCompletion(name: Text, kind: Text, signature: Text, info: Text = t"")
case class ApiCompletions(completions: List[ApiCompletion])        // the completion response
case class ApiSessionsList(sessions: List[Text])      // GET  /api/sessions
case class ApiSessionCreated(session: Text)           // POST /api/sessions
case class ApiError(error: Text, bolt: Text)          // a 400/404 error body and its bolt code

object ApiError:
  def apply(bolt: fulminate.Bolt, error: Text): ApiError = ApiError(error, bolt.text)

  // The body of a 404: the session named in the path does not exist.
  def missing(name: Text): ApiError =
    ApiError(FlameBolts(FlameBolts.web, 2), t"no session named '$name'")

// An evaluation result: `status` is `"ran"` or `"error"`; the remaining fields mirror the
// plain-text REPL result (`name = value : tpe`, plus captured stdout and any diagnostics), each
// empty when absent.
case class ApiResult
  ( status:      Text,
    value:       Text = t"",
    tpe:         Text = t"",
    output:      Text = t"",
    name:        Text = t"",
    diagnostics: Text = t"",
    base:        Text = t"" )   // the type `tpe` widens to, when `tpe` is a singleton

// The browser-side editor and styling. No `$` (it would interpolate) and `\n` is written
// `\\n` so the served script carries a real newline escape. Selects its two controls by
// tag — the page has exactly one `<pre>` (the log) and one `<code>` (the editor).

// Maps a typed `Repl.Reply` (from `react`) to the flat JSON result the REST API returns: the
// reply's blocks, told apart (`Blocks.parts`), each part as the plain text Pyrocosm makes of
// it, so that the API says what every other front-end shows, in text which is safe to
// serialize straight to JSON. What the line printed is the reply's own text.
def apiResult(reply: Repl.Reply): ApiResult =
  val parts: Blocks.Parts = Blocks.parts(reply)
  val problems: Text = plain(parts.problems)

  reply match
    case Repl.Reply.Ran(_, _, output, tpe, name, _, _, _, _) =>
      val value: Text = parts.value.lay(t""):
        case inline: Inline => plain(List(Block.Paragraph(List(inline))))
        case block: Block   => plain(List(block))

      ApiResult
        ( t"ran", value, tpe.let(_.text).or(t""), output, name.or(t""), problems,
          base = tpe.let(_.base).or(t"") )

    case Repl.Reply.Threw(_, output, _, _, _, _) =>
      ApiResult(t"error", output = output, diagnostics = problems)

    case Repl.Reply.Failed(_, message) => ApiResult(t"error", diagnostics = message)
    case _                             => ApiResult(t"error", diagnostics = problems)

// The width the API's text is set at: the compiler's own page width, since no reader's
// terminal is known.
private val apiWidth: Int = 80

// Blocks as plain text, without escape sequences, as a terse report has them (`Reports`): a
// diagnostic as one line, of its severity and its message, and anything else (a value, a stack
// trace, a table of bytecode) as the terminal renderer sets it plainly.
private def plain(blocks: List[Block]): Text =
  import pyrocosm.standardRendering.given
  val renderer: TerminalRenderer = TerminalRenderer(ribbons = false)

  Reports.lines(blocks, apiWidth, Manner.Terse, renderer).map(_.text.plain).join(t"\n")

// The `Content-Type` for every JSON API response, and a helper that frames a JSON string as a
// fixed-length body under a given status (`Http.Status` carries an `apply(headers, body)`).
private val jsonHeaders: List[Http.Header] =
  List(Http.Header(t"content-type", t"application/json; charset=utf-8"))

private def jsonResponse(status: Http.Status, body: Text): Http.Response =
  status(jsonHeaders, Http.Body.Fixed(body.in[Data]))

object LocalEngine:
  // A request whose answer threw: reported as a `Failed` under its id, carrying the code of the
  // error it was reported on account of.
  def failed(id: Int, error: Throwable): Repl.Reply.Failed =
    val bolt: fulminate.Bolt = FlameBolts(FlameBolts.web, 1).carrying(FlameBolts.of(error))
    Repl.failed(id, bolt, error.toString.tt)

// The engine of a front-end in the process which holds the sessions, a page's and a terminal's
// alike: a connection to them, called directly. Replies to a request go to its callback; what
// the connection pushes of its own accord (an asynchronous submission's streamed output and
// eventual result) goes to the sink, as over a socket. A session the connection starts is made
// as `rendering` and `switches` say (`Sessions#connection`), which are the sessions' own unless
// the front-end gives its own: a terminal's output keeps its colour, and a page's does not.
class LocalEngine
  ( sessions:  Sessions[3.9],
    rendering: Optional[Repl.Rendering] = Unset,
    switches:  Optional[Repl.Switches]  = Unset )
  ( using Monitor, System, Probate )
extends Engine:

  private val nextId: Atomic.Int = Atomic(1)

  // The reply callbacks still awaited, by request id: a table written in place behind a lock of
  // its own, so a registration and its delivery cannot interleave, and neither copies the
  // callbacks of the other requests in flight.
  private val callbacks: Registry.Shared[Int, Repl.Reply -> Unit] = Registry.Shared()

  @volatile private var sink: Repl.Reply -> Unit = _ => ()

  private val connection: sessions.Connection =
    val send: Repl.Reply => Unit = (reply: Repl.Reply) => deliver(reply)

    caps.unsafe.unsafeAssumePure:
      rendering.lay(sessions.connection(send)): (rendering: Repl.Rendering) =>
        switches.lay(sessions.connection(send, rendering)): (switches: Repl.Switches) =>
          sessions.connection(send, rendering, switches)

  private def deliver(reply: Repl.Reply): Unit = reply match
    case Repl.Reply.Output(_, _, _)     => sink(reply)
    case Repl.Reply.Warming(_, _, _)    => sink(reply)
    case Repl.Reply.Advising(_)         => sink(reply)
    case Repl.Reply.Advised(_, _, _, _) => sink(reply)
    case Repl.Reply.Diagnosing(_)       => sink(reply)

    case _ =>
      val id = Repl.replyId(reply)

      // Claimed atomically: the callback is removed and read in one step, under the table's
      // lock, so a reply can be delivered only once. It is called outside it.
      val callback: Optional[Repl.Reply -> Unit] = callbacks(_.pull(id, Unset))
      callback.lay(sink(reply))(_(reply))

  // Answered on a task of its own, as the socket server answers each request, so a keystroke's
  // handler returns as soon as it has asked: a `Tokenize` may typecheck for the scope row, which
  // must not hold up the WebSocket thread, nor the keystrokes behind it.
  //
  // `respond` may throw an `Error` that `react`'s own guards miss; answered as a `Failed` under the
  // same id, or the callback would never be claimed and the page's entry never settle.
  def request(request: Int => Repl.Request)(reply: Repl.Reply => Unit): Unit =
    val id = nextId.ere(_ + 1)
    val callback: Repl.Reply -> Unit = caps.unsafe.unsafeAssumePure(reply)
    callbacks(_.put(id, callback))
    val message: Repl.Request = request(id)

    async:
      try connection.respond(message).let(deliver)
      catch case error: Throwable => deliver(LocalEngine.failed(id, error))

    ()

  def send(request: Int => Repl.Request): Unit =
    val id = nextId.ere(_ + 1)
    val message: Repl.Request = request(id)

    async:
      try connection.respond(message)
      catch case error: Throwable => sink(LocalEngine.failed(id, error))

    ()

  def pushed(sink: Repl.Reply => Unit): Unit = this.sink = caps.unsafe.unsafeAssumePure(sink)
  // The front-end has gone: its connection leaves its session, which is closed if it was the
  // front-end's own.
  def close(): Unit = connection.close()

// The JSON REST API: a plain request/response HTTP API over the daemon's sessions, the same a
// page and a terminal are in, served alongside the browser UI. `POST /api/sessions` creates a
// session, which lasts until the daemon stops, since the API holds no connection whose end
// would close it; `GET /api/sessions` lists them; `POST /api/sessions/{name}/eval` runs the
// JSON body's `code` on that session; `POST /api/sessions/{name}/complete` returns the
// tab-completion candidates at a cursor `offset` in `code`. Routing is exact-string, so the
// `{name}` path segment is peeled off by stripping the fixed prefix and suffix. Anything else
// is not the API's (`Unset`).
private def restApi
  ( apiSessions: Sessions[3.9], help: List[Text] -> Map[Text, Text] )
  ( request: Http.Request )
  ( using Monitor )
:   Optional[Http.Response] =

  request.target match
    case t"/api/sessions" if request.method == Http.Post =>
      jsonResponse(Http.Ok, ApiSessionCreated(apiSessions.create(lasting = true)).in[Json].show)

    case t"/api/sessions" if request.method == Http.Get =>
      jsonResponse(Http.Ok, ApiSessionsList(apiSessions.names).in[Json].show)

    case target if request.method == Http.Post &&
      target.starts(t"/api/sessions/") && target.ends(t"/eval") =>
      val name: Text = target.chomp(t"/api/sessions/").chomp(t"/eval", Rtl)
      val missing: Text = ApiError.missing(name).in[Json].show

      apiSessions.session(name).lay(jsonResponse(Http.NotFound, missing)): repl =>
        // Read and parse the body as `{"code": "…"}`; a stream/parse failure yields `Unset` → 400.
        // `react` is synchronous (async mode has no REST analogue), so evaluate directly with a
        // fixed id.
        safely(request.body().memoize.utf8.read[Json].as[ApiEval]) match
          case eval: ApiEval =>
            jsonResponse(Http.Ok, apiResult(repl.react(0, eval.code)).in[Json].show)

          case _ =>
            val error: ApiError =
              ApiError
                ( FlameBolts(FlameBolts.web, 3, 1),
                  t"the request body must be JSON: {\"code\": \"…\"}" )
            jsonResponse(Http.BadRequest, error.in[Json].show)

    case target if request.method == Http.Post &&
      target.starts(t"/api/sessions/") && target.ends(t"/complete") =>
      val name: Text = target.chomp(t"/api/sessions/").chomp(t"/complete", Rtl)
      val missing: Text = ApiError.missing(name).in[Json].show

      apiSessions.session(name).lay(jsonResponse(Http.NotFound, missing)): repl =>
        // Body is `{"code": "…", "offset": N}`; a stream/parse failure yields `Unset` → 400. The
        // cursor is clamped to the code, then the engine's completions at that point are returned:
        // Scala members/keywords, or the `/`-command completions when `code` starts with `/`.
        safely(request.body().memoize.utf8.read[Json].as[ApiComplete]) match
          case req: ApiComplete =>
            val offset: Int = req.offset.max(0).min(req.code.length)

            val found: List[Repl.CompletionItem] = repl.completionsAt(req.code, offset)
            val infos: Map[Text, Text] = help(found.bind(_.qualified.lay(Nil)(List(_))))

            val items: List[ApiCompletion] =
              found.map: item =>
                ApiCompletion
                  ( item.name, item.kind, item.signature, item.qualified.let(infos.at(_)).or(t"") )

            jsonResponse(Http.Ok, ApiCompletions(items).in[Json].show)

          case _ =>
            val error: ApiError =
              ApiError
                ( FlameBolts(FlameBolts.web, 3, 2),
                  t"the request body must be JSON: {\"code\": \"…\", \"offset\": N}" )

            jsonResponse(Http.BadRequest, error.in[Json].show)

    case _ => Unset


// The web REPL, as a serving of it shares it between its pages. Flame's `Tool.Web` is Pyrocosm's
// `WebService`, made in the client, which has the command line's library; this is what it is
// made of, which needs none of that: what is prepared once for a serving, and the opening of a
// page.
object WebRepl:
  // What every page of one serving shares: the sessions a page may be in, and may switch
  // between; the REST API, which answers what the front-end does not; and the opening of a
  // page for its reader. Each was made under the serving's own `Monitor`, which the opening of
  // a page is not given, so each holds it.
  case class Served
    ( sessions: Sessions[3.9],
      api:      Http.Request -> Optional[Http.Response],
      open:     pyrocosm.Audience -> ReplInterface )

  // Makes what a serving shares, over `sessions`: the daemon's, which its terminals are in
  // too, so that a session is one whichever front-end shows it. Each page starts a fresh
  // randomly-named session and may `/session`-switch to any other; the REST API names the
  // session of each request. `help` gives Fuel's line about each of some names, and `pages`
  // the page which documents each.
  def prepare
    ( sessions: Sessions[3.9],
      help:     List[Text] -> Map[Text, Text] = _ => Map(),
      pages:    List[Text] -> Map[Text, Text] = _ => Map() )
    ( using Monitor, System, Probate )
  :   Served =

    // The API's results are the same blocks, which `apiResult` renders as plain text, so an
    // API caller gets a `value` field it can use.
    val api: Http.Request -> Optional[Http.Response] =
      caps.unsafe.unsafeAssumePure(restApi(sessions, help)(_))

    // A page is opened for its reader, in whose language Flame's own words are said. It may
    // not stop the server, which is the daemon's to stop.
    val open: pyrocosm.Audience -> ReplInterface =
      caps.unsafe.unsafeAssumePure: (audience: pyrocosm.Audience) =>
        val engine: LocalEngine = caps.unsafe.unsafeAssumePure(LocalEngine(sessions))

        val options: ReplInterface.Options =
          ReplInterface.Options
            ( navigation = true, quitAllowed = false, help = help, pages = pages,
              locale = audience.locale() )

        val interface: ReplInterface = caps.unsafe.unsafeAssumePure(ReplInterface(engine, options))
        interface.start()
        interface

    Served(sessions, api, open)
