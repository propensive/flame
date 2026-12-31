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

import java.util.concurrent as juc

import anticipation.*
import gossamer.*
import rudiments.*
import vacuous.*

// The inputs a session has had: each line which was submitted to it (`Repl#react`), whichever
// front-end submitted it, with when it began, how long it took, and the reply it was answered
// with. A front-end keeps what it shows of its own lines; this is the session's own record, for
// whoever comes to a session without having watched it, as an agent does (`McpServer`).
//
// The record is bounded: the newest `Inputs.kept` inputs, and fewer where their replies are
// large, so that a session which prints a great deal does not keep all of it for as long as it
// lasts. An input is numbered from one, in the order the inputs began, and keeps its number
// when those before it are forgotten.
object Inputs:
  // How many inputs are kept, and how many characters of them, of their code and their replies
  // together.
  val kept: Int = 200
  val budget: Int = 4000000

  // One input. It is `running` from when it began until it is answered, which `await` waits
  // for; `printed` is what it has printed so far, where whoever submitted it has it told
  // (`print`), and is left empty once the reply, which has it all, is in.
  final class Entry(val ordinal: Int, val code: Text, val started: Long):
    private val settled: juc.CountDownLatch = juc.CountDownLatch(1)
    private val partial: StringBuffer = StringBuffer()

    @volatile
    private var answer: Optional[Repl.Reply] = Unset

    @volatile
    private var ended: Long = 0L

    def running: Boolean = ended == 0L
    def reply: Optional[Repl.Reply] = answer

    // How long the input took, or has taken so far, in milliseconds.
    def elapsed: Long = (if running then java.lang.System.currentTimeMillis else ended) - started

    // A chunk of what the input prints, tagged by its stream as the engine streams it
    // (`Repl.streamChunks`).
    def print(chunk: Text): Unit = if running then partial.append(chunk.s)
    def printed: Text = partial.toString.tt

    // Waits until the input is answered, for no longer than `millis`: whether it has been.
    def await(millis: Long): Boolean =
      try settled.await(millis.max(0L), juc.TimeUnit.MILLISECONDS)
      catch case _: InterruptedException => !running

    private[flame] def end(reply: Optional[Repl.Reply]): Unit =
      answer = reply
      ended = java.lang.System.currentTimeMillis.max(1L)
      partial.setLength(0)
      settled.countDown()

    // How much of the budget the input takes.
    private[flame] def size: Int = code.length + answer.lay(0): reply =>
      reply match
        case Repl.Reply.Ran(_, _, output, _, _, _, _, _, blocks) => output.length + blocks.length
        case Repl.Reply.Threw(_, output, _, _, _, blocks)        => output.length + blocks.length
        case Repl.Reply.Rejected(_, _, _, blocks)                => blocks.length
        case Repl.Reply.Crashed(_, _, _, blocks)                 => blocks.length
        case Repl.Reply.Failed(_, message)                       => message.length
        case _                                                   => 0

class Inputs():
  // When the session began, in milliseconds since the epoch.
  val began: Long = java.lang.System.currentTimeMillis

  private val entries: java.util.ArrayDeque[Inputs.Entry] = java.util.ArrayDeque()
  private var total: Int = 0

  // How many inputs the session has had, kept or not.
  def count: Int = synchronized(total)

  // The inputs which are kept, the oldest first.
  def all: List[Inputs.Entry] = synchronized:
    var list: List[Inputs.Entry] = Nil
    val iterator = entries.descendingIterator.nn
    while iterator.hasNext do list = iterator.next.nn :: list
    list

  def apply(ordinal: Int): Optional[Inputs.Entry] = all.seek(_.ordinal == ordinal)

  // How many of the inputs which are kept are running.
  def running: Int = all.count(_.running)

  // Begins an input, which `end` answers.
  def begin(code: Text): Inputs.Entry = synchronized:
    total += 1
    val entry: Inputs.Entry = Inputs.Entry(total, code, java.lang.System.currentTimeMillis)
    entries.addLast(entry)
    trim()
    entry

  def end(entry: Inputs.Entry, reply: Optional[Repl.Reply]): Unit = synchronized:
    entry.end(reply)
    trim()

  // Forgets the oldest inputs, until those which are left are within the bounds; the newest is
  // kept whatever its size.
  private def trim(): Unit =
    var size: Int = 0
    entries.forEach { entry => size += entry.nn.size }

    while entries.size > 1 && (entries.size > Inputs.kept || size > Inputs.budget) do
      size -= entries.removeFirst.nn.size
