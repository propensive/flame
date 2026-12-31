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

import pyrocosm.{McpService, Tool}

// Flame as an MCP server: the tools an agent calls to use the REPL as a person does, which is
// to open a session for a project or join one there is, submit code to it, and read what came
// back; and the resource describing them. Every answer is a JSON value of an `Api` type, made
// by `Answering`.
//
// The sessions are the daemon's (`FlameSessions`), which the terminal REPL, the web REPL and
// the REST API are in too: a session an agent opens is listed to a person, who may join it,
// and an agent may submit to a session a person started.
//
// The server is a service of the daemon (`McpService`), which every Flame daemon runs from its
// start; the machine's Pyrocosm hub answers for it, and serves its tools with every other
// tool's at its own `/mcp`, each under Flame's name: `flame_evaluate`, `flame_sessions`.
//
// An evaluation is waited for only so long: `evaluate` answers within its `wait`, with the
// result or with an evaluation which is still `running`, and `evaluation` is asked again with
// the number it gave, since a call which waited for a line that never ends would never be
// answered. One which has outlasted a wait is a job of the daemon's, whose `cancel`
// interrupts it.
//
// The server is made from Pyrocosm's (`pyrocosm.McpServer`), which every tool's is: its
// session, its version, its documentation, and the four tools every daemon answers, of what
// it is and serves (`daemon`) and of its jobs (`jobs`, `job`, `cancel`).
object McpServer extends pyrocosm.McpServer(t"flame"):
  def description: Text =
    t"The sessions of the Flame REPL: opening one for a project, evaluating Scala in it, and " +
      t"reading what it has been given and has answered"

  def release: Text = Flame.version

  override def daemon(): pyrocosm.McpServer.Daemon = super.daemon()
  override def jobs(): List[pyrocosm.McpServer.Job] = super.jobs()
  override def job(id: Text): List[pyrocosm.McpServer.Job] = super.job(id)
  override def cancel(id: Text): Boolean = super.cancel(id)

  @tool
  @about
    ( "The REPL sessions of the Flame daemon, by name: those people have open in a terminal " +
      "or a browser, and those agents have opened. Any of them can be given to `evaluate`" )
  def sessions(): List[Api.Session] = Answering.sessions()

  @tool
  @about
    ( "Starts a session for the project at or above the directory `workspace`, which is " +
      "written in full, and answers with it. Its lines see that directory as the working " +
      "directory, and it starts with what the project's `.pyrocosm/flame/config.tel` and the " +
      "user's configure: compiler settings, language features and a classpath. `name` calls " +
      "it that, where one is not chosen for it. It lasts until `close`, or the daemon's end" )
  def open(workspace: Text, name: Optional[Text]): Api.Opened = Answering.open(workspace, name)

  @tool
  @about
    ( "Closes a session, with everything defined in it: `true` once it is closed. A session " +
      "somebody has open in a terminal or a browser is theirs, and is not closed" )
  def close(session: Text): Boolean = Answering.close(session)

  @tool
  @about
    ( "Submits `code` to a session, as a line typed at the REPL is: Scala of one or more " +
      "lines, which may use what earlier inputs defined, or a `/` command such as " +
      "`/classpath`. Answers with what the REPL shows: the result's name, type and value, " +
      "what was printed, the compiler's diagnostics, or the exception thrown. It waits `wait` " +
      "milliseconds, 15000 where that is not given and never more than 60000; an evaluation " +
      "which is still `running` then is asked for again with `evaluation`" )
  def evaluate(session: Text, code: Text, wait: Optional[Int]): Api.Evaluation =
    Answering.evaluate(session, code, wait)

  @tool
  @about
    ( "One input of a session, by its number, as `evaluate` answers: with its result if it " +
      "has ended, having waited `wait` milliseconds for that (none, where it is not given), " +
      "and what it has printed so far if it is still `running`" )
  def evaluation(session: Text, input: Int, wait: Optional[Int]): Api.Evaluation =
    Answering.evaluation(session, input, wait)

  @tool
  @about
    ( "Asks every input a session is running to stop, as `/interrupt` does, whoever " +
      "submitted it. One which is sleeping, waiting or checking for it ends as " +
      "`interrupted`; one which takes no notice is left running in the background" )
  def interrupt(session: Text): Api.Interruption = Answering.interrupt(session)

  @tool
  @about
    ( "The inputs a session has had and what each was answered, the oldest first, whoever " +
      "submitted them: the `last` of them, 20 where that is not given and never more than " +
      "50, and only those numbered below `before`, where that is given. Long texts are cut " +
      "shorter than `evaluation` gives them" )
  def history(session: Text, last: Optional[Int], before: Optional[Int]): Api.History =
    Answering.history(session, last, before)

  @tool
  @about
    ( "The names a session's inputs have defined, the newest first, each with its type: " +
      "every `val`, `var` and `def`, and every result the REPL named. A later definition of " +
      "a name replaces an earlier one. Classes, givens and imports are not listed: " +
      "`history` has the inputs which made them, and `/context` lists the imports" )
  def scope(session: Text): List[Api.Binding] = Answering.scope(session)

  @tool
  @about
    ( "The completions the REPL offers at the character `offset` of `code`, which is its " +
      "end where that is not given, in the scope of a session: the members of an " +
      "expression after a `.`, the names in scope, keywords, and the `/` commands. " +
      "Nothing is evaluated. No more than `limit` are given, 50 where that is not given" )
  def completions
    ( session: Text, code: Text, offset: Optional[Int], limit: Optional[Int] )
  :   Api.Completions =

    Answering.completions(session, code, offset, limit)

  @resource("flame://docs")
  @about("How to use this server: its tools, what they answer with, and how a session is shared")
  def docs: Text = documentation

  // The port the daemon serves this server on, from its start: none of its own (0) where
  // neither `mcp-port` nor `--mcp-port` says one, since the machine's hub answers for the
  // server at its own `/mcp`. Declared here, beside the service which reads it, and named
  // among Flame's settings as `ui.McpPort`.
  val listening: Tool.PortSetting =
    Tool.port(t"mcpPort", 0, t"the port on which the daemon serves the MCP server")

  // The `mcp` service, which the daemon runs for as long as it lives. The port is a setting
  // the service declares, so that `--mcp-port` is read where the daemon starts as `mcp-port`
  // in a configuration is.
  val service: McpService =
    unsafely(McpService(McpServer, listening.default, declared = List(listening.setting)))
