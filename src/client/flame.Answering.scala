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

import soundness.*

import dysasymptotics.linearSize
import environments.javaBaseEnvironment
import logging.silentLogging
import probates.awaitProbate
import pyrocosm.standardRendering.given
import pyrocosm.{Block, Inline, Job, Jobs, TerminalRenderer, Tone, Tool}
import systems.javaBaseSystem
import threads.platformThreads

// What the daemon tells its MCP server (`McpServer`): each tool's answer, as an `Api` type,
// from the daemon's sessions (`FlameSessions`) and the record each keeps of its inputs
// (`Inputs`). A question which cannot be answered is an `Api.Error`, which says why.
//
// An agent holds no connection to a session, as the REST API holds none: a session it starts
// is nobody's own, and lasts until it is closed (`close`) or the daemon stops; and it submits
// to a session without joining it, so it is never counted among those who are in one.
object Answering:
  // How long `evaluate` waits for an input where it is not told, and the longest it or
  // `evaluation` will, in milliseconds.
  val waited: Int = 15000
  val patience: Int = 60000

  // How many characters any one text of an evaluation may have, and of one in a history; and
  // how many diagnostics an evaluation lists.
  val bound: Int = 20000
  val brief: Int = 2000
  val noted: Int = 50

  // How many inputs `history` lists where it is not told, and at most; and how many
  // completions are given where no limit is.
  val recent: Int = 20
  val most: Int = 50
  val offered: Int = 50

  // The width blocks are set at: no reader's terminal is known.
  val width: Int = 120

  private def instant(millis: Long): Text = java.time.Instant.ofEpochMilli(millis).nn.toString.tt

  private def unanswerable(reason: Api.Error.Reason): Nothing =
    unsafely(abort(Api.Error(reason)))

  private def daemon: Sessions[3.9] = FlameSessions.sessions

  private def repl(name: Text): Repl[3.9] =
    daemon.session(name).or(unanswerable(Api.Error.Reason.UnknownSession(name)))

  private def session(name: Text, repl: Repl[3.9]): Api.Session =
    Api.Session
      ( name, ReplContext.of(repl.session).let(_.workingDirectory), instant(repl.inputs.began),
        repl.inputs.count, repl.inputs.running, daemon.holding(name) )

  // The sessions there are, in the order of their names; none are made by asking.
  def sessions(): List[Api.Session] =
    FlameSessions.names.bind: name =>
      daemon.session(name).lay(Nil: List[Api.Session]) { repl => List(session(name, repl)) }

  // The commands a session of the project starts with, as a launch of the terminal REPL in
  // its directory would have them with no flag given (`Workspace`): the settings, then the
  // language features, then the classpath. One source gives each list, the project's file
  // ahead of the user's, and the language features are the project's alone; a path is
  // resolved against the project's root.
  private def startup(project: Tool.Project): List[Text] =
    def listed(name: Text): Optional[List[Text]] = Tool.listed(project.config, name)

    def shared(name: Text): List[Text] =
      listed(name).or(Tool.listed(Flame.userConfig, name)).or(Nil)

    shared(t"set").distinct.map { name => t"/set $name" } +
      listed(t"language").or(Nil).distinct.map { name => t"/language $name" } +
      shared(t"classpath").map { entry => t"/classload ${project.resolve(entry).encode}" }

  // The daemon's own environment, which a session an agent starts has: no shell started it.
  private def environment: Map[Text, Text] =
    var pairs: List[(Text, Text)] = Nil
    java.lang.System.getenv.nn.forEach { (key, value) => pairs = (key.nn.tt, value.nn.tt) :: pairs }
    Map(pairs*)

  // Starts a session for the project `workspace` is in, and runs what its configuration
  // starts one with; each command is waited for, since the next may need it.
  def open(workspace: Text, name: Optional[Text]): Api.Opened =
    val directory: Boolean =
      workspace.starts(t"/") &&
        safely(java.nio.file.Files.isDirectory(java.nio.file.Path.of(workspace.s))).or(false)

    if !directory then unanswerable(Api.Error.Reason.NoWorkspace(workspace))
    val project: Tool.Project = Flame.project(workspace)

    project.file.let: file =>
      if project.config.absent then unanswerable(Api.Error.Reason.Unreadable(file.encode))

    val commands: List[Text] = startup(project)

    val chosen: Optional[Text] =
      name.let(_.trim).let { name => if name == t"" then Unset else name }

    val called: Text = chosen.lay(daemon.create(lasting = true)): name =>
      daemon.open(name) match
        case Sessions.Opening.Created => name
        case Sessions.Opening.Exists  => unanswerable(Api.Error.Reason.Exists(name))
        case Sessions.Opening.Taken   => unanswerable(Api.Error.Reason.Taken(name))

    val made: Repl[3.9] = repl(called)
    ReplContext.set(made.session, ReplContext.Values(workspace, environment))

    val started: List[Api.Started] = commands.map: command =>
      val entry: Inputs.Entry = submit(called, made, command, patience)
      val answer: Api.Evaluation = evaluation(called, entry, brief)
      Api.Started(command, answer.input, answer.outcome, answer.message)

    // With nothing to start with, the session is warmed up while its first input is written.
    if commands.nil then made.prime()
    Api.Opened(session(called, made), project.file.let(_.encode), started)

  def close(name: Text): Boolean = daemon.end(name) match
    case Sessions.Ending.Closed  => true
    case Sessions.Ending.Missing => unanswerable(Api.Error.Reason.UnknownSession(name))
    case Sessions.Ending.Held    => unanswerable(Api.Error.Reason.Held(name))

  // The id of the job an input is, once it is one.
  private def job(session: Text, input: Int): Text = t"$session-$input"

  // An input which is being answered, and whether it has become a job of the daemon's: it
  // becomes one when a call has waited for it in vain, and ends as one when it is answered,
  // and the two are told apart here, so that a job is not begun for an input which has ended.
  private final class Flight(session: Text, repl: Repl[3.9], entry: Inputs.Entry):
    private var begun: Boolean = false
    private var over: Boolean = false

    def outlast(): Unit = synchronized:
      if !over && !begun then
        begun = true
        val line: Text = entry.code.cut(t"\n").head
        val shown: Text = if line.length > 60 then t"${line.keep(60)}…" else line
        val stop: () => Unit = () => repl.interrupt().unit

        Jobs.shared.begin
          ( Inline.text(t"$session: $shown"), t"mcp", id = job(session, entry.ordinal) )
          ( stop )

    def end(): Unit = synchronized:
      over = true

      if begun then
        val outcome: Job.Outcome = entry.reply match
          case Repl.Reply.Ran(_, _, _, _, _, _, _, _, _) => Job.Outcome.Succeeded
          case reply: Repl.Reply.Threw                   =>
            if trace(reply).absent then Job.Outcome.Cancelled else Job.Outcome.Failed

          case _ => Job.Outcome.Failed

        Jobs.shared.finish(job(session, entry.ordinal), outcome)

  // Submits `code` to a session on a thread of its own, which lasts as long as the input
  // does, and waits `millis` for its answer: the input, answered or not.
  private def submit(session: Text, repl: Repl[3.9], code: Text, millis: Int): Inputs.Entry =
    val entry: Inputs.Entry = repl.inputs.begin(code)
    val flight: Flight = Flight(session, repl, entry)

    // The threads the input is supervised on are that thread's own, and ended with it: they
    // are nobody's to account for.
    val runnable: Runnable = caps.unsafe.unsafeAssumePure: () =>
      try
        caps.unsafe.unsafeDiscardUses:
          unsafely:
            supervise:
              repl.settle(entry, entry.ordinal, chunk => entry.print(chunk))
              ()
      catch case _: Throwable => if entry.running then repl.inputs.end(entry, Unset)
      finally flight.end()

    val thread: Thread = Thread(runnable, t"flame-mcp-$session-${entry.ordinal}".s)
    thread.setDaemon(true)
    thread.start()
    if !entry.await(millis.max(0).min(patience).toLong) then flight.outlast()
    entry

  def evaluate(session: Text, code: Text, wait: Optional[Int]): Api.Evaluation =
    val found: Repl[3.9] = repl(session)
    evaluation(session, submit(session, found, code, wait.or(waited)), bound)

  def evaluation(session: Text, input: Int, wait: Optional[Int]): Api.Evaluation =
    val entry: Inputs.Entry =
      repl(session).inputs(input).or(unanswerable(Api.Error.Reason.UnknownInput(session, input)))

    wait.let { millis => entry.await(millis.max(0).min(patience).toLong) }
    evaluation(session, entry, bound)

  def interrupt(session: Text): Api.Interruption =
    val (lines, strays) = repl(session).interrupt()
    Api.Interruption(lines, strays)

  def history(session: Text, last: Optional[Int], before: Optional[Int]): Api.History =
    val found: Repl[3.9] = repl(session)

    val earlier: List[Inputs.Entry] =
      found.inputs.all.filter { entry => before.lay(true)(entry.ordinal < _) }

    val wanted: Int = last.or(recent).max(0).min(most)
    val surplus: Int = (earlier.count(_ => true) - wanted).max(0)

    Api.History
      ( session, found.inputs.count, earlier.skip(surplus).map(evaluation(session, _, brief)) )

  // The names the inputs which are kept have defined, the newest first, and each once: a
  // `val`, a `var` or a `def` by what its line says (`Repl.definitionKind`), and a result by
  // the name the engine gave it.
  def scope(session: Text): List[Api.Binding] =
    def binding(entry: Inputs.Entry): Optional[Api.Binding] = entry.reply match
      case Repl.Reply.Ran(_, _, output, tpe, name, _, _, spans, _) =>
        Repl.definitionKind(entry.code) match
          case (t"def", defined: Text) =>
            Api.Binding(defined, t"def", said(output, spans), entry.ordinal)

          case (kind: Text, defined: Text) =>
            Api.Binding(defined, kind, tpe.let(_.plain), entry.ordinal)

          case _ =>
            name.let(Api.Binding(_, t"result", tpe.let(_.plain), entry.ordinal))

      case _ =>
        Unset

    def recur(todo: List[Inputs.Entry], seen: List[Text], done: List[Api.Binding])
    :   List[Api.Binding] =

      todo match
        case entry :: more =>
          binding(entry).lay(recur(more, seen, done)): binding =>
            if seen.has(binding.name) then recur(more, seen, done)
            else recur(more, binding.name :: seen, binding :: done)

        case _ =>
          done.reverse

    recur(repl(session).inputs.all.reverse, Nil, Nil)

  def completions(session: Text, code: Text, offset: Optional[Int], limit: Optional[Int])
  :   Api.Completions =

    val found: Repl[3.9] = repl(session)
    val place: Int = offset.or(code.length).max(0).min(code.length)

    // Supervised on threads which are ended before the candidates are returned.
    val all: List[Repl.CompletionItem] =
      caps.unsafe.unsafeDiscardUses(unsafely(supervise(found.completionsAt(code, place))))

    val some: List[Repl.CompletionItem] = all.keep(limit.or(offered).max(0))

    // Fuel's line about each, from the index of the project the session is in.
    val help: List[Text] -> Map[Text, Text] =
      ReplContext.of(found.session).let(_.workingDirectory).lay(FuelHelp.here)(FuelHelp.of(_))

    val infos: Map[Text, Text] = help(some.bind(_.qualified.lay(Nil: List[Text])(List(_))))

    Api.Completions
      ( all.count(_ => true),
        some.map: item =>
          Api.Completion(item.name, item.kind, item.signature, item.qualified.let(infos.at(_))) )

  // ── Rendering ───────────────────────────────────────────────────────────────────────────
  private def renderer: TerminalRenderer = TerminalRenderer(ribbons = false)

  private def plain(blocks: List[Block]): Text =
    if blocks.nil then t"" else SemanticRender.stripAnsi(renderer.plain(blocks, width))

  private def plain(form: Inline | Block): Text = form match
    case inline: Inline => SemanticRender.stripAnsi(renderer.phrase(List(inline)).plain)
    case block: Block   => plain(List(block))

  // What was printed on a stream, of an output and the spans of its captured runs.
  private def printed(output: Text, spans: List[Repl.OutputSpan], stream: Text): Text =
    val runs: List[Text] = spans.filter(_.stream == stream).map: span =>
      output.segment(span.start.z till (span.start + span.length).z)

    SemanticRender.stripAnsi(runs.join)

  // What the engine itself said: whatever of an output lies outside its captured runs.
  private def said(output: Text, spans: List[Repl.OutputSpan]): Optional[Text] =
    def recur(todo: List[Repl.OutputSpan], at: Int, done: List[Text]): List[Text] = todo match
      case span :: more =>
        val gap: Text = if span.start > at then output.segment(at.z till span.start.z) else t""
        recur(more, span.start + span.length, gap :: done)

      case _ =>
        ((if at < output.length then output.skip(at) else t"") :: done).reverse

    val text: Text = SemanticRender.stripAnsi(recur(spans, 0, Nil).join).trim
    if text == t"" then Unset else text

  // The stack trace among a reply's blocks, which a line that threw has, and one that was
  // interrupted has not.
  private def trace(reply: Repl.Reply): Optional[Block.Trace] =
    Blocks.of(reply).seek { case Block.Trace(_) => true; case _ => false }.let:
      case trace: Block.Trace => trace
      case _                  => Unset

  // The places a line's tokens are marked at, the marks of adjacent tokens as one.
  private def marks(tokens: List[Repl.Token]): List[Api.Mark] =
    def severity(note: Block.Note): Text =
      if note.style == Block.Note.Style.Caution then t"warning" else t"error"

    def recur(todo: List[Block.Note], done: List[Api.Mark]): List[Api.Mark] = todo match
      case note :: more =>
        val mark: Api.Mark =
          Api.Mark(severity(note), note.line + 1, note.start + 1, note.end - note.start)

        done match
          case last :: earlier
            if last.severity == mark.severity && last.line == mark.line &&
              last.column + last.length == mark.column =>

            recur(more, last.copy(length = last.length + mark.length) :: earlier)

          case _ =>
            recur(more, mark :: done)

      case _ =>
        done.reverse

    recur(Blocks.marks(tokens), Nil)

  // An input as an agent is told of it, no text of it longer than `limit`.
  private def evaluation(session: Text, entry: Inputs.Entry, limit: Int): Api.Evaluation =
    var truncated: Boolean = false

    def clip(text: Text): Text =
      if text.length <= limit then text else
        truncated = true
        t"${text.keep(limit)}${Api.cut}"

    def clipped(text: Optional[Text]): Optional[Text] = text.let(clip(_))

    def diagnostics(blocks: List[Block]): List[Api.Diagnostic] =
      val all: List[Api.Diagnostic] = blocks.bind:
        case Block.Diagnostic(tone, _, message, _, detail, code) =>
          val severity: Text =
            if tone == Tone.Failure then t"error"
            else if tone == Tone.Warning then t"warning"
            else t"info"

          List(Api.Diagnostic(severity, code.let(_.label), clip(plain(message + detail))))

        case _ =>
          Nil

      if all.count(_ => true) > noted then truncated = true
      all.keep(noted)

    // Whatever of the blocks which say what is wrong is no diagnostic and no stack trace: a
    // notice, as of an interruption, which is what it says, without the band it is shown
    // behind.
    def remarks(blocks: List[Block]): Optional[Text] =
      val others: List[Block] = blocks.bind:
        case Block.Diagnostic(_, _, _, _, _, _) => Nil
        case Block.Trace(_)                     => Nil
        case Block.Notice(_, _, content)        => content
        case block                              => List(block)

      if others.nil then Unset else plain(others).trim

    def both(left: Optional[Text], right: Optional[Text]): Optional[Text] =
      left.lay(right) { left => right.lay(left) { right => t"$left\n$right" } }

    val started: Text = instant(entry.started)
    val id: Text = job(session, entry.ordinal)
    val listed: Optional[Text] = if Jobs.shared(id).present then id else Unset
    val reply: Optional[Repl.Reply] = entry.reply

    def answer
      ( outcome:     Optional[Text],
        name:        Optional[Text]         = Unset,
        tpe:         Optional[Repl.TypeText] = Unset,
        value:       Optional[Text]         = Unset,
        stdout:      Text                   = t"",
        stderr:      Text                   = t"",
        message:     Optional[Text]         = Unset,
        diagnostics: List[Api.Diagnostic]   = Nil,
        marks:       List[Api.Mark]         = Nil,
        thrown:      Optional[Api.Thrown]   = Unset )
    :   Api.Evaluation =

      val code: Text = clip(entry.code)
      val out: Text = clip(stdout)
      val err: Text = clip(stderr)
      val shown: Optional[Text] = clipped(value)
      val told: Optional[Text] = clipped(message)

      Api.Evaluation
        ( session, entry.ordinal, code, outcome.absent, outcome, name, tpe.let(_.text),
          tpe.let(_.base), shown, out, err, told, diagnostics, marks.keep(noted), thrown, started,
          entry.elapsed, truncated, listed )

    reply match
      case ran @ Repl.Reply.Ran(_, _, output, tpe, name, _, highlight, spans, _) =>
        val parts: Blocks.Parts = Blocks.parts(ran)

        answer
          ( t"ran", name, tpe, parts.value.let(plain(_)),
            printed(output, spans, Repl.stdoutStream), printed(output, spans, Repl.stderrStream),
            both(said(output, spans), remarks(parts.problems)), diagnostics(parts.problems),
            marks(highlight) )

      case rejected @ Repl.Reply.Rejected(_, _, highlight, _) =>
        val problems: List[Block] = Blocks.of(rejected)

        answer
          ( t"rejected", message = remarks(problems), diagnostics = diagnostics(problems),
            marks = marks(highlight) )

      case threw @ Repl.Reply.Threw(_, output, _, _, spans, _) =>
        val problems: List[Block] = Blocks.parts(threw).problems

        val thrown: Optional[Api.Thrown] = trace(threw).let: trace =>
          val stack: Optional[Block.Trace.Stack] = trace.stacks.head

          Api.Thrown
            ( stack.let { stack => t"${stack.qualifier}${stack.className}" }.or(t""),
              clip(stack.let { stack => Inline.plain(stack.message) }.or(t"")),
              clip(plain(List(trace))) )

        answer
          ( if thrown.absent then t"interrupted" else t"threw",
            stdout = printed(output, spans, Repl.stdoutStream),
            stderr = printed(output, spans, Repl.stderrStream),
            message = both(said(output, spans), remarks(problems)), thrown = thrown )

      case crashed @ Repl.Reply.Crashed(_, _, highlight, _) =>
        val problems: List[Block] = Blocks.of(crashed)

        answer
          ( t"crashed", message = remarks(problems), diagnostics = diagnostics(problems),
            marks = marks(highlight) )

      case Repl.Reply.Failed(_, message) =>
        answer(t"failed", message = message)

      case _ =>
        if !entry.running then answer(t"failed", message = t"the input was not answered") else
          val chunks: List[(Text, Text)] = Repl.streamChunks(entry.printed)

          def stream(name: Text): Text =
            SemanticRender.stripAnsi(chunks.filter(_(0) == name).map(_(1)).join)

          answer(Unset, stdout = stream(Repl.stdoutStream), stderr = stream(Repl.stderrStream))
