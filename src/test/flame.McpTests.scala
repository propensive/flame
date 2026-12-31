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

import soundness.*

import codepages.utf8Codepage
import dysasymptotics.linearSize
import logging.silentLogging
import probates.awaitProbate
import pyrocosm.Jobs
import sortingAlgorithms.timsort
import strategies.throwUnsafely
import systems.javaBaseSystem
import threads.platformThreads

// Tests for what an agent is told over MCP: each answer `Answering` makes of the daemon's
// sessions, which are real ones, compiling and running what they are given; and the server
// itself (`McpServer`), asked as a client asks it, in JSON-RPC, by the way the daemon's `mcp`
// service answers a request. No daemon is started and no port is bound: the sessions are those
// this process would hold if it were one (`FlameSessions`), and they are closed at the end.
object McpTests extends Suite(m"Flame MCP tests"):
  // How long an input which is expected to end is waited for.
  private val patient: Int = Answering.patience

  // A scratch directory, which lasts until `discard` deletes it: a session's workspace has to
  // be there for as long as the session is.
  private def scratch(): Text =
    java.nio.file.Files.createTempDirectory("flame-mcp").nn.toRealPath().nn.toString.tt

  private def discard(directory: Text): Unit =
    val root: java.nio.file.Path = java.nio.file.Path.of(directory.s).nn

    if java.nio.file.Files.exists(root) then
      val paths = java.nio.file.Files.walk(root).nn

      try
        paths.sorted(java.util.Comparator.reverseOrder()).nn
        . forEach(java.nio.file.Files.delete(_))
      finally paths.close()

  private def write(directory: Text, file: Text, content: Text): Unit =
    val path: java.nio.file.Path = java.nio.file.Path.of(directory.s, file.s).nn
    java.nio.file.Files.createDirectories(path.getParent)
    java.nio.file.Files.writeString(path, content.s)

  // The code of the error a question is refused with, or nothing if it is answered.
  private def refused(question: => Any): Text =
    try
      question
      t""
    catch case error: Api.Error => error.bolt.text

  private def wait(attempts: Int)(condition: => Boolean): Unit =
    if attempts > 0 && !condition then
      Thread.sleep(100)
      wait(attempts - 1)(condition)

  // The threads the server started which are still running, each of which is an input's.
  private def threads(): List[Text] = List.build: found =>
    Thread.getAllStackTraces.nn.keySet.nn.forEach: thread =>
      val name: Text = thread.nn.getName.nn.tt
      if thread.nn.isAlive && name.starts(t"flame-mcp-") then found.add(name)

  // A body of fixed bytes, as a request is sent with one.
  private def spring(data: Data): Stream.Source[Data] = new Stream.Source[Data]:
    def apply()(using Tactic[Truncation.Error]): Stream[Data] over Credit = Stream(data)

  private def text(response: Http.Response): Text =
    safely(response.body.stream.memoize.utf8).or(t"")

  // A request to the server, as a client would POST it, answered in-process.
  private def post(session: Optional[Text], body: Text): Optional[Http.Response] =
    val headers: List[Http.Header] =
      List
        ( Http.Header(t"content-type", t"application/json"),
          Http.Header(t"accept", t"application/json, text/event-stream") ) +
        session.lay(Nil: List[Http.Header]): id => List(Http.Header(t"mcp-session-id", id))

    val request: Http.Request =
      Http.Request(Http.Post, 1.1, ip"127.0.0.1", t"/mcp", headers, spring(body.in[Data]))

    McpServer.service.answer(request)

  private def rpc(id: Int, method: Text, params: Text): Text =
    t"""{"jsonrpc":"2.0","id":$id,"method":"$method","params":$params}"""

  private def call(session: Optional[Text], id: Int, tool: Text, arguments: Text): Text =
    post(session, rpc(id, t"tools/call", t"""{"name":"$tool","arguments":$arguments}"""))
    . let(text(_)).or(t"")

  // A text as a JSON string, for the arguments of a call.
  private def quoted(text: Text): Text =
    val escaped: Text = text.sub(t"\\", t"\\\\").sub(t"\"", t"\\\"").sub(t"\n", t"\\n")
    t"\"$escaped\""

  def run(): Unit =
    val root: Text = scratch()
    val configured: Text = scratch()
    val unread: Text = scratch()
    write(configured, t".pyrocosm/flame/config.tel", t"tel 1.0\nset feature\n")
    write(unread, t".pyrocosm/flame/config.tel", t"tel 1.0\nset   \n   feature\n          deeper\n")

    suite(m"What the daemon answers"):
      val opened: Api.Opened = Answering.open(root, Unset)
      val first: Text = opened.session.name

      // How many inputs the session began with: none, unless the user's own configuration
      // starts every session with something, which these tests count from.
      val base: Int = opened.session.inputs

      def evaluate(code: Text): Api.Evaluation = Answering.evaluate(first, code, patient)

      test(m"a session is opened for a workspace, and listed"):
        val listed: Optional[Api.Session] = Answering.sessions().seek(_.name == first)

        ( opened.session.workspace, base - opened.startup.count(_ => true),
          opened.configuration, listed.let(_.workspace), listed.let(_.connections) )

      . assert(_ == (root, 0, Unset, root, 0))

      test(m"an expression is answered with its name, its type and its value"):
        val answer: Api.Evaluation = evaluate(t"1 + 1")

        ( answer.running, answer.outcome, answer.value, answer.tpe, answer.base,
          answer.name.present, answer.input - base, answer.diagnostics, answer.thrown,
          answer.truncated )

      . assert(_ == (false, t"ran", t"2", t"2", t"Int", true, 1, Nil, Unset, false))

      test(m"a definition is used by a later input"):
        val defined: Api.Evaluation = evaluate(t"val answer = 40")
        val used: Api.Evaluation = evaluate(t"answer + 2")
        (defined.name, defined.outcome, used.value, used.outcome)

      . assert(_ == (t"answer", t"ran", t"42", t"ran"))

      test(m"what a line prints is told apart by its stream"):
        val code: Text =
          t"""{ println("to the output"); java.lang.System.err.println("to the error") }"""

        val answer: Api.Evaluation = evaluate(code)

        (answer.outcome, answer.stdout.trim, answer.stderr.trim)

      . assert(_ == (t"ran", t"to the output", t"to the error"))

      test(m"a line which does not compile is rejected, with what is wrong and where"):
        val answer: Api.Evaluation = evaluate(t"""val count: Int = "many"""")

        ( answer.outcome, answer.value, answer.diagnostics.map(_.severity).to[Set],
          answer.diagnostics.exists(_.message.contains(t"Int")), answer.marks.map(_.line).to[Set],
          answer.marks.map(_.severity).to[Set] )

      . assert(_ == (t"rejected", Unset, Set(t"error"), true, Set(1), Set(t"error")))

      test(m"a line which throws is answered with the exception and its stack trace"):
        val answer: Api.Evaluation = evaluate(t"""sys.error("boom")""")

        ( answer.outcome, answer.thrown.let(_.message), answer.thrown.let(_.exception),
          answer.thrown.let(_.trace.contains(t"boom")) )

      . assert(_ == (t"threw", t"boom", t"java.lang.RuntimeException", true))

      test(m"a `def` is answered with its signature, and a command with what it lists"):
        val defined: Api.Evaluation = evaluate(t"def twice(number: Int): Int = number*2")
        val listed: Api.Evaluation = evaluate(t"/context")

        ( defined.outcome, defined.message.let(_.contains(t"twice")), listed.outcome,
          listed.message.present )

      . assert(_ == (t"ran", true, t"ran", true))

      test(m"a second session does not see what the first defined"):
        val second: Text = Answering.open(root, Unset).session.name
        val answer: Api.Evaluation = Answering.evaluate(second, t"answer + 2", patient)
        val closed: Boolean = Answering.close(second)
        (second != first, answer.outcome, closed, Answering.sessions().exists(_.name == second))

      . assert(_ == (true, t"rejected", true, false))

      test(m"a long evaluation is answered as running, with what it has printed, and is a job"):
        val code: Text = t"""{ println("begun"); Thread.sleep(600000) }"""
        val begun: Api.Evaluation = Answering.evaluate(first, code, 100)
        wait(300)(Answering.evaluation(first, begun.input, Unset).stdout.contains(t"begun"))
        val during: Api.Evaluation = Answering.evaluation(first, begun.input, Unset)
        val job: Optional[pyrocosm.Job] = Jobs.shared(during.job.or(t""))
        val running: Int = Answering.sessions().seek(_.name == first).let(_.running).or(0)
        val interruption: Api.Interruption = Answering.interrupt(first)
        val ended: Api.Evaluation = Answering.evaluation(first, begun.input, patient)
        wait(100)(Jobs.shared(during.job.or(t"")).let(!_.running).or(true))

        ( begun.running, begun.outcome, during.stdout.trim, job.let(_.running), running,
          interruption.lines, ended.running, ended.outcome, ended.message,
          Jobs.shared(during.job.or(t"")).let(_.outcome.let(_.word)) )

      . assert:
          _ ==
            ( true, Unset, t"begun", true, 1, 1, false, t"interrupted", t"Interrupted",
              t"cancelled" )

      test(m"a long evaluation is interrupted by calling off its job"):
        val code: Text = t"""{ println("begun again"); Thread.sleep(600000) }"""
        val begun: Api.Evaluation = Answering.evaluate(first, code, 100)
        wait(300)(Answering.evaluation(first, begun.input, Unset).stdout.contains(t"begun"))
        val cancelled: Boolean = McpServer.cancel(begun.job.or(t""))
        val ended: Api.Evaluation = Answering.evaluation(first, begun.input, patient)
        (begun.running, begun.job.present, cancelled, ended.outcome)

      . assert(_ == (true, true, true, t"interrupted"))

      test(m"an evaluation which ends in time is no job"):
        val answer: Api.Evaluation = evaluate(t"2 + 2")
        (answer.job, Jobs.shared(t"$first-${answer.input}").present)

      . assert(_ == (Unset, false))

      test(m"a value which is very long is cut short, and said to be"):
        val answer: Api.Evaluation = evaluate(t""""flame"*20000""")
        val brief: Api.History = Answering.history(first, 1, Unset)

        ( answer.outcome, answer.truncated, answer.value.let(_.ends(Api.cut)),
          answer.value.let(_.length <= Answering.bound + Api.cut.length),
          brief.entries.map(_.truncated),
          brief.entries.map(_.value.let(_.length <= Answering.brief + Api.cut.length)) )

      . assert(_ == (t"ran", true, true, true, List(true), List(true)))

      test(m"the history is the session's inputs, the oldest first, and can be asked for in part"):
        val whole: Api.History = Answering.history(first, 50, Unset)
        val latest: Api.History = Answering.history(first, 2, Unset)
        val early: Api.History = Answering.history(first, 2, base + 4)

        ( whole.inputs == whole.entries.count(_ => true),
          whole.entries.skip(base).map(_.input - base).keep(3),
          whole.entries.skip(base).map(_.code).keep(2), latest.entries.map(_.input) ==
            List(whole.inputs - 1, whole.inputs), early.entries.map(_.input - base),
          Answering.history(first, Unset, Unset).entries.count(_ => true) <= Answering.recent )

      . assert:
          _ == (true, List(1, 2, 3), List(t"1 + 1", t"val answer = 40"), true, List(2, 3), true)

      test(m"a line somebody else submitted is in the history, and its session is theirs"):
        val sessions: Sessions[3.9] = FlameSessions.sessions
        val connection: sessions.Connection = supervise(sessions.connection(_ => ()))

        supervise:
          connection.respond(Repl.Request.Join(1, first))
          connection.respond(Repl.Request.Submit(2, t"val theirs = 7"))

        val held: Text = refused(Answering.close(first))
        val joined: Int = Answering.sessions().seek(_.name == first).let(_.connections).or(0)
        connection.close()
        val left: Int = Answering.sessions().seek(_.name == first).let(_.connections).or(0)
        val seen: Api.Evaluation = evaluate(t"theirs + 1")

        ( Answering.history(first, 2, Unset).entries.map(_.code), seen.value, held, joined, left )

      . assert(_ == (List(t"val theirs = 7", t"theirs + 1"), t"8", t"↯/f.19.8.5", 1, 0))

      test(m"the scope is what the inputs have named, the newest first, each once"):
        evaluate(t"val answer = \"forty-two\"")
        val scope: List[Api.Binding] = Answering.scope(first)

        ( scope.seek(_.name == t"answer").let { binding => (binding.kind, binding.tpe) },
          scope.count(_.name == t"answer"), scope.seek(_.name == t"twice").let(_.kind),
          scope.seek(_.name == t"twice").let(_.tpe.let(_.contains(t"Int"))),
          scope.exists(_.kind == t"result"), scope.map(_.input) == scope.map(_.input).sort.reverse )

      . assert(_ == ((t"val", t"String"), 1, t"def", true, true, true))

      test(m"completions are offered in a session's scope, and no more than are asked for"):
        val members: Api.Completions = Answering.completions(first, t"answer.len", Unset, Unset)
        val few: Api.Completions = Answering.completions(first, t"answer.", Unset, 3)
        val commands: Api.Completions = Answering.completions(first, t"/cl", Unset, Unset)

        ( members.candidates.exists(_.name == t"length"), few.candidates.count(_ => true),
          few.total > 3, commands.candidates.map(_.kind).to[Set] )

      . assert(_ == (true, 3, true, Set(t"command")))

      test(m"a session starts with what its project's configuration says"):
        val started: Api.Opened = Answering.open(configured, Unset)
        val closed: Boolean = Answering.close(started.session.name)

        // The project's `set` is the whole of that list; the user's own configuration may add
        // a classpath, which comes after it.
        ( started.configuration.let(_.ends(t"/.pyrocosm/flame/config.tel")),
          started.startup.keep(1).map(_.command), started.startup.keep(1).map(_.outcome),
          started.startup.keep(1).map(_.message), started.startup.keep(1).map(_.input),
          started.session.inputs == started.startup.count(_ => true), closed )

      . assert:
          _ ==
            ( true, List(t"/set feature"), List(t"ran"), List(t"feature enabled"), List(1), true,
              true )

      test(m"a session is opened under a name, once"):
        val name: Text = t"mcp-test-${java.lang.Long.toString(java.lang.System.nanoTime, 36).nn.tt}"
        val named: Api.Opened = Answering.open(root, name)
        val again: Text = refused(Answering.open(root, name))
        val closed: Boolean = Answering.close(name)
        (named.session.name == name, again, closed)

      . assert(_ == (true, t"↯/f.19.8.3", true))

      test(m"what cannot be answered is refused with its code"):
        ( refused(Answering.evaluate(t"no-such-session", t"1", Unset)),
          refused(Answering.history(t"no-such-session", Unset, Unset)),
          refused(Answering.close(t"no-such-session")),
          refused(Answering.open(t"$root/nowhere", Unset)),
          refused(Answering.open(t"relative", Unset)),
          refused(Answering.evaluation(first, 100000, Unset)),
          refused(Answering.open(unread, Unset)) )

      . assert:
          _ ==
            ( t"↯/f.19.8.1", t"↯/f.19.8.1", t"↯/f.19.8.1", t"↯/f.19.8.2", t"↯/f.19.8.2",
              t"↯/f.19.8.6", t"↯/f.19.8.7" )

      test(m"a session is closed, and is no longer listed"):
        (Answering.close(first), Answering.sessions().exists(_.name == first))

      . assert(_ == (true, false))

    suite(m"The server"):
      val client: Text = t"""{"name":"test","version":"0"}"""

      val versioned: Text =
        t"""{"protocolVersion":"2025-06-18","capabilities":{},"clientInfo":$client}"""

      val opened: Optional[Http.Response] = post(Unset, rpc(1, t"initialize", versioned))

      val session: Optional[Text] =
        opened.let(_.textHeaders.seek(_.key.lower == t"mcp-session-id").let(_.value)).or(Unset)

      val listing: Text = post(session, rpc(2, t"tools/list", t"{}")).let(text(_)).or(t"")

      test(m"a session is opened, with the server named"):
        (session.present, opened.let(text(_)).let(_.contains(t""""flame"""")))

      . assert(_ == (true, true))

      test(m"every tool is listed"):
        List
          ( t"sessions", t"open", t"close", t"evaluate", t"evaluation", t"interrupt",
            t"history", t"scope", t"completions", t"cancel", t"daemon", t"jobs", t"job" )
        . filter { tool => !listing.contains(t""""name": "$tool"""") }

      . assert(_ == Nil)

      test(m"the listing of the tools is small enough to send to every client"):
        listing.length

      . assert(_ < 100000)

      test(m"the documentation is a resource"):
        post(session, rpc(3, t"resources/read", t"""{"uri":"flame://docs"}"""))
        . let(text(_)).let(_.contains(t"Flame's MCP server"))

      . assert(_ == true)

      val begun: Text = call(session, 4, t"open", t"""{"workspace":${quoted(root)}}""")
      val first: Text = Answering.sessions().seek(_.workspace == root).let(_.name).or(t"")

      def evaluate(id: Int, name: Text, code: Text): Text =
        val arguments: Text =
          t"""{"session":${quoted(name)},"code":${quoted(code)},"wait":$patient}"""

        call(session, id, t"evaluate", arguments)

      test(m"a session is opened through the server, with its optional parameter left out"):
        (first != t"", begun.contains(first), begun.contains(t"isError"))

      . assert(_ == (true, true, false))

      test(m"a value is evaluated through the server"):
        val answer: Text = evaluate(5, first, t"6*7")
        (answer.contains(t"42"), answer.contains(t"Int"), answer.contains(t"isError"))

      . assert(_ == (true, true, false))

      test(m"a definition is used by a later input through the server"):
        evaluate(6, first, t"val elsinore = \"a castle\"")
        evaluate(7, first, t"elsinore.length").contains(t"""\"value\": \"8\"""")

      . assert(_ == true)

      test(m"a compile error is told through the server, and is no failure of the tool"):
        val answer: Text = evaluate(8, first, t"val ghost: Int = \"hamlet\"")
        (answer.contains(t"rejected"), answer.contains(t"error"), answer.contains(t"isError"))

      . assert(_ == (true, true, false))

      test(m"a thrown exception is told through the server"):
        val answer: Text = evaluate(9, first, t"""sys.error("something is rotten")""")

        ( answer.contains(t"threw"), answer.contains(t"something is rotten"),
          answer.contains(t"java.lang.RuntimeException") )

      . assert(_ == (true, true, true))

      test(m"printed output is told through the server"):
        evaluate(10, first, t"""println("the rest is silence")""")
        . contains(t"the rest is silence")

      . assert(_ == true)

      test(m"a second session does not see the first's definitions through the server"):
        call(session, 11, t"open", t"""{"workspace":${quoted(root)}}""")

        val second: Text =
          Answering.sessions().seek { each => each.workspace == root && each.name != first }
          . let(_.name).or(t"")

        val answer: Text = evaluate(12, second, t"elsinore.length")
        val closed: Text = call(session, 13, t"close", t"""{"session":${quoted(second)}}""")
        (second != t"", answer.contains(t"rejected"), closed.contains(t"true"))

      . assert(_ == (true, true, true))

      test(m"the history and the scope are read through the server"):
        val history: Text =
          call(session, 14, t"history", t"""{"session":${quoted(first)},"last":2}""")

        val scope: Text = call(session, 15, t"scope", t"""{"session":${quoted(first)}}""")

        ( history.contains(t"the rest is silence"), history.contains(t"6*7"),
          scope.contains(t"elsinore"), scope.contains(t"isError") )

      . assert(_ == (true, false, true, false))

      test(m"a tool which cannot answer says why, after its code"):
        val answer: Text = call(session, 16, t"scope", t"""{"session":"no-such-session"}""")

        ( answer.contains(t"isError"),
          answer.contains(t"there is no session called no-such-session") )

      . assert(_ == (true, true))

      test(m"the sessions are listed through the server, and one is closed"):
        val listed: Text = call(session, 17, t"sessions", t"{}")
        val closed: Text = call(session, 18, t"close", t"""{"session":${quoted(first)}}""")

        ( listed.contains(first), closed.contains(t"true"),
          Answering.sessions().exists(_.name == first) )

      . assert(_ == (true, true, false))

    suite(m"What the suite leaves behind"):
      test(m"no thread the server started for an input is still running when it ends"):
        FlameSessions.stop()
        wait(200)(threads().nil)
        discard(root)
        discard(configured)
        discard(unread)
        threads()

      . assert(_ == Nil)
