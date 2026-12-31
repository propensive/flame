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


// The JSON an agent sees: the types the MCP server's tools answer with (`McpServer`), each
// made by `Answering` of what the daemon's sessions hold. An instant is ISO 8601 text in UTC,
// and a duration is in milliseconds. A line and a column are counted from one. The texts which
// are vocabularies are Flame's own words: an evaluation's `outcome` is `ran`, `rejected`,
// `threw`, `interrupted`, `crashed` or `failed`, and absent while it runs; a diagnostic's
// `severity` is `error`, `warning` or `info`.
//
// Every text an answer holds is bounded, since a value's rendering, or what a line printed,
// may be of any size: one which was cut short ends with `Api.cut`, and its evaluation says
// that it is `truncated`.
object Api:
  // What a text which was cut short ends with.
  val cut: Text = t"\n… (truncated)"

  // What a tool says when it cannot answer: ↯/f.19.8, with a variant for each reason. The
  // message is the whole explanation, and says what to ask instead.
  object Error:
    object Reason:
      given communicable: Reason is Communicable =
        case UnknownSession(name) =>
          m"there is no session called $name; `sessions` lists those there are"

        case NoWorkspace(workspace) =>
          m"$workspace is not a directory; a workspace is a directory, written in full"

        case Exists(name) =>
          m"there is already a session called $name, which `evaluate` can be given as it is"

        case Taken(name) =>
          m"the name $name is taken on this machine, by something of another tool's"

        case Held(name) =>
          m"somebody is in the session $name, which is theirs to leave"

        case UnknownInput(session, input) =>
          m"the session $session keeps no input numbered $input; `history` lists those it keeps"

        case Unreadable(file) =>
          m"the configuration file $file could not be read as a TEL document"

    enum Reason(val number: Int):
      case UnknownSession(name: Text)             extends Reason(1)
      case NoWorkspace(workspace: Text)           extends Reason(2)
      case Exists(name: Text)                     extends Reason(3)
      case Taken(name: Text)                      extends Reason(4)
      case Held(name: Text)                       extends Reason(5)
      case UnknownInput(session: Text, input: Int) extends Reason(6)
      case Unreadable(file: Text)                 extends Reason(7)

  case class Error(reason: Error.Reason)(using Diagnostics)
  extends fulminate.Error(m"$reason"):
    override def bolt: fulminate.Bolt = FlameBolts(FlameBolts.client, 8, reason.number)

  // The descriptions too long for a line of their own, for the `@memo`s below to name.
  private[flame] val nameMemo: Text =
    t"what the session is called, as `brave-otter`, which names it to every tool here, to " +
      t"`flame --join`, and to `/session` in the terminal and web REPLs"

  private[flame] val workspaceMemo: Text =
    t"the directory the session's lines see as the working directory: the one it was opened " +
      t"for, or the one its terminal was started in; absent where nobody has said one"

  private[flame] val outcomeMemo: Text =
    t"how it ended: `ran`; `rejected`, since it did not compile; `threw`; `interrupted`; " +
      t"`crashed`, which is the compiler's doing; or `failed`, where the engine could not " +
      t"answer; absent while it runs"

  private[flame] val messageMemo: Text =
    t"what the REPL itself said of the input, where it said anything: an import's or a " +
      t"setting's confirmation, a `def`'s signature, a command's listing, or why it was not " +
      t"answered"

  private[flame] val jobMemo: Text =
    t"the id of the daemon's job the evaluation is, once it has outlasted a call's wait: " +
      t"`job` shows it, and `cancel` interrupts it"

  private[flame] val markMemo: Text =
    t"the places in the code the diagnostics are about, in the order they stand in it"

  case class Session
    ( @memo(nameMemo)
      name: Text,
      @memo(workspaceMemo)
      workspace: Optional[Text],
      @memo(t"when the session was started")
      started: Text,
      @memo(t"how many inputs it has had, from every front-end which has been in it")
      inputs: Int,
      @memo(t"how many of its inputs are still running")
      running: Int,
      @memo(t"how many terminals and pages are in it now; an agent is never counted")
      connections: Int )

  case class Diagnostic
    ( @memo(t"`error`, `warning` or `info`")
      severity: Text,
      @memo(t"the diagnostic's bolt code, where it has one")
      code: Optional[Text],
      @memo(t"what the compiler said, as plain text")
      message: Text )

  case class Mark
    ( @memo(t"`error` or `warning`")
      severity: Text,
      @memo(t"the line of the code, counted from one")
      line: Int,
      @memo(t"the column of the line the place begins at, counted from one")
      column: Int,
      @memo(t"how many characters of the line the place is")
      length: Int )

  case class Thrown
    ( @memo(t"the class of the exception, with its package")
      exception: Text,
      @memo(t"the exception's message")
      message: Text,
      @memo(t"the stack trace as the REPL shows it, with each cause after it")
      trace: Text )

  case class Evaluation
    ( @memo(t"the session the input was submitted to")
      session: Text,
      @memo(t"the input's number in its session, counted from one, which `evaluation` takes")
      input: Int,
      @memo(t"the code which was submitted")
      code: Text,
      @memo(t"whether it is still being compiled or run")
      running: Boolean,
      @memo(outcomeMemo)
      outcome: Optional[Text],
      @memo(t"the name the result is bound to, which later inputs may use")
      name: Optional[Text],
      @memo(t"the result's type")
      tpe: Optional[Text],
      @memo(t"the type the result's type widens to, where that is a singleton type")
      base: Optional[Text],
      @memo(t"the result's value, as the REPL shows it, in plain text")
      value: Optional[Text],
      @memo(t"what it printed on standard output, so far if it is running")
      stdout: Text,
      @memo(t"what it printed on standard error, so far if it is running")
      stderr: Text,
      @memo(messageMemo)
      message: Optional[Text],
      @memo(t"the compiler's errors and warnings")
      diagnostics: List[Diagnostic],
      @memo(markMemo)
      marks: List[Mark],
      @memo(t"the exception it threw, where it threw one")
      thrown: Optional[Thrown],
      @memo(t"when it was submitted")
      started: Text,
      @memo(t"how long it took, or has taken so far, in milliseconds")
      elapsed: Long,
      @memo(t"whether any text of this answer was cut short for its length")
      truncated: Boolean,
      @memo(jobMemo)
      job: Optional[Text] )

  case class Started
    ( @memo(t"the command, as it would be typed: `/set`, `/language` or `/classload`")
      command: Text,
      @memo(t"its number among the session's inputs, by which `evaluation` shows it in full")
      input: Int,
      @memo(t"how it ended, as an evaluation's `outcome`; absent if it is still running")
      outcome: Optional[Text],
      @memo(t"what the REPL said of it: that a setting is enabled, or why it is not")
      message: Optional[Text] )

  case class Opened
    ( @memo(t"the session which was started")
      session: Session,
      @memo(t"the project's configuration file which was read, where there is one")
      configuration: Optional[Text],
      @memo(t"the commands the configuration starts a session with, each as it was answered")
      startup: List[Started] )

  case class History
    ( @memo(t"the session")
      session: Text,
      @memo(t"how many inputs the session has had, of which only the latest are kept")
      inputs: Int,
      @memo(t"the inputs asked for, the oldest first, each as `evaluation` answers but shorter")
      entries: List[Evaluation] )

  case class Binding
    ( @memo(t"the name, as a later input would write it")
      name: Text,
      @memo(t"`val`, `var` or `def`, or `result` for a value the REPL named itself")
      kind: Text,
      @memo(t"its type, or a `def`'s signature")
      tpe: Optional[Text],
      @memo(t"the number of the input which defined it")
      input: Int )

  case class Interruption
    ( @memo(t"how many running inputs were asked to stop")
      lines: Int,
      @memo(t"how many inputs interrupted before have still not stopped, and were asked again")
      strays: Int )

  case class Completion
    ( @memo(t"what would be written")
      name: Text,
      @memo(t"what kind of thing it is: a method, a value, a type, a keyword, a command")
      kind: Text,
      @memo(t"its signature or type; a command's or a setting's description")
      signature: Text,
      @memo(t"Fuel's line of documentation about it, where the project has one")
      info: Optional[Text] )

  case class Completions
    ( @memo(t"how many candidates there are, of which no more than the limit are given")
      total: Int,
      @memo(t"the candidates, in the order the REPL offers them")
      candidates: List[Completion] )
