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

import classloaders.threadContextClassloader
import dysasymptotics.linearSize
import filesystemBackends.javaBaseFilesystem
import internetAccess.online
import logging.silentLogging
import pathInterfaces.pathOnLinux
import probates.awaitProbate
import pyrocosm.{Block, Control, Event, Inline, Shares, Token, Tone}
import socketBackends.javaBaseSockets
import strategies.throwUnsafely
import systems.javaBaseSystem
import temporaryDirectories.systemTemporaryDirectory
import threads.platformThreads

object Wire:
  // The connection is made through the `Connectable` instance directly rather than the `duplex`
  // loan, so it outlives a single block and the tests keep their `try`/`finally` shape.
  def tcp(port: Port over Tcp)(using Online): Wire^ =
    val endpoint: Endpoint[Tcp.Port] = t"localhost".as[Hostname] on port
    Wire(caps.unsafe.unsafeAssumePure(Connectable.tcpEndpoint).connect(endpoint, Unset))

  def domain(path: Text): Wire^ =
    Wire(Connectable.uds.connect(Uds(path), Unset))

// One framed connection to a REPL server, as the client speaks it: each request and reply is a
// record framed by its four-byte big-endian length (`obligatory.LengthPrefix`) carrying a BinTEL
// body. The reply frames are pulled from one iterator held for the connection's lifetime, so a
// test may exchange several requests over the same connection.
// A capability: the connection and its reply iterator are live resources, so a `Wire` carries
// them in its capture set rather than laundering them away.
class Wire(duplex: Duplex) extends caps.ExclusiveCapability:
  private lazy val replies: Iterator[Data]^ = duplex.source.chunks.frames[LengthPrefix]

  def send(request: Repl.Request): Unit =
    duplex.send(zephyrine.Stream(LengthPrefix.encode(request.bintel)))

  def exchange(request: Repl.Request): Repl.Reply =
    send(request)
    // `next()` pulls the next frame from the connection, or finds it closed; `@unchecked`, as
    // the compiler cannot see that `Iterator.Exhausted` is never `Data`.
    (replies.next(): @unchecked) match
      case Iterator.Exhausted => panic(m"the server closed the connection without replying")
      case frame: Data        => Bintel.read[Repl.Reply](frame)

  def close(): Unit = safely(duplex.close())

// Every `Repl` and `Sessions` a test makes, registered as it is made (`Opened(Opened(Repl()))`) so
// that `isolated` can close it when the test's block ends. Each keeps a warm compiler alive until
// it is closed (see `Repl#close`), so a suite that merely dropped them would exhaust any heap.
//
// Each block registers against a deque OF ITS OWN, not one global stack indexed by depth: test
// blocks run on several threads at once (a `probably` worker, fume's event stream), so a
// depth-based scheme let one block close a `Repl` another block was still using — closing it
// retires its scope inspector (see `Repl#close`), whose executor then REJECTS the inspection
// already on its way, which `ScopeInspector#inspect` reports as an empty scope. The deque is
// inherited by the threads a block spawns, so a `Repl` opened off-thread still belongs to the block
// that opened it.
// A value as the text a reader sees: its exhibit, as phrasing or as flow, through the plain
// rendering of Pyrocosm's terminal renderer, which is how the REST API says it.
private def plainly(form: Inline | Block): Text =
  import pyrocosm.standardRendering.given
  val renderer: pyrocosm.TerminalRenderer = pyrocosm.TerminalRenderer(ribbons = false)

  form match
    case inline: Inline => renderer.phrase(List(inline)).plain
    case block: Block   => renderer.plain(List(block), 80)

// The value of an outcome, which carries it as its exhibit, encoded for the bridge.
private def shown(value: Optional[Text]): Optional[Text] =
  value.let: (exhibit: Text) => plainly(ExhibitRender.decode(exhibit))

// The value of a reply, from its blocks, and what it says is wrong, as plain text.
private def valueOf(reply: Repl.Reply): Optional[Text] = Blocks.parts(reply).value.let(plainly(_))

private def problemsOf(reply: Repl.Reply): Text =
  import pyrocosm.standardRendering.given
  val problems: List[Block] = Blocks.parts(reply).problems
  if problems.nil then t"" else pyrocosm.TerminalRenderer(ribbons = false).plain(problems, 80)

object Opened:
  private type Closeable = Repl[?] | Sessions[?]

  private val current: InheritableThreadLocal[java.util.ArrayDeque[Closeable]] =
    new InheritableThreadLocal[java.util.ArrayDeque[Closeable]]:
      override def initialValue(): java.util.ArrayDeque[Closeable] = java.util.ArrayDeque()

  def apply[value <: Closeable](value: value): value =
    val opened = current.get.nn
    opened.synchronized(opened.push(value))
    value

  // Runs `block` against a registry of its own, closing everything the block opened — newest
  // first — once it has finished, and restoring the enclosing block's registry.
  def closing[result](block: => result): result =
    val enclosing = current.get.nn
    val opened = java.util.ArrayDeque[Closeable]()
    current.set(opened)

    try block finally
      current.set(enclosing)
      closeAll(opened)

  private def closeAll(opened: java.util.ArrayDeque[Closeable]): Unit =
    val next: Optional[Closeable] =
      opened.synchronized(if opened.isEmpty then Unset else Optional(opened.pop()))

    next.let: value =>
      value match
        case repl: Repl[?]         => repl.close()
        case sessions: Sessions[?] => sessions.close()

      closeAll(opened)

// `supervise`, closing whatever the block opened (see `Opened`) once it has finished. The
// threads it is supervised on are ended before it returns, so they are not a test's to account
// for: a test is to be pure.
def isolated[result](block: Monitor ?=> result)(using Codepoint): result =
  caps.unsafe.unsafeDiscardUses(Opened.closing(supervise(block)))

// Mimics a standard-REPL session: `size` references `greeting`, a field of the
// enclosing object, by simple name (as `var name = …` would be in the Scala REPL).
// `session` reads `size` once, mutates `greeting`, then reads it again — the
// second read should track the change (a live binding), not the captured value.
object ReplFixture:
  var greeting: String = "hello"

  def session
    ( using Scalac[3.9, Toolchain.Universe.Classfile], Classloader, TemporaryDirectory, Monitor,
            System, Probate )
  :   (Repl.Outcome, Repl.Outcome) =

    val repl = Repl[3.9]:
      def size: Int = greeting.length

    Opened(repl)

    val before: Repl.Outcome = repl.interpret(t"size")
    greeting = "changed"
    (before, repl.interpret(t"size"))

// Fuel's help index, as its publisher declares it (`fuel.Help`): the layout of the share
// `FuelHelp` reads.
case class FuelEntry(@key address: Text, info: Text)
case class FuelIndex(entry: List[FuelEntry])

// The pages Fuel publishes beside the index, and the share in which Fuel says where its site
// is served, for as long as it is (`FuelHelp.pages`).
case class FuelPage(@key address: Text, url: Text)
case class FuelPages(page: List[FuelPage])
case class FuelSite(address: Text, pid: Text)

object Tests extends Suite(m"Flame Tests"):
  def run(): Unit =
    suite(m"REPL tests"):
      given Scalac[3.9, Toolchain.Universe.Classfile] = Scalac(Nil)

      test(m"a definition is visible on a later line"):
        isolated:
          val repl = Opened(Repl())
          repl.interpret(t"val x = 40")
          repl.interpret(t"println(x + 2)")

      . assert:
          case Repl.Outcome.Ran(_, _, _, _, _) => true
          case _                               => false

      test(m"an import persists to a later line"):
        isolated:
          val repl = Opened(Repl())
          repl.interpret(t"import scala.collection.mutable.ListBuffer")
          repl.interpret(t"ListBuffer(1, 2, 3)")

      . assert:
          case Repl.Outcome.Ran(_, _, _, _, _) => true
          case _                               => false

      test(m"an import of a session definition persists to a later line"):
        isolated:
          val repl = Opened(Repl())
          repl.interpret(t"object Foo { object Bar { def hi = 42 } }")
          repl.interpret(t"import Foo.Bar")
          repl.interpret(t"Bar.hi")

      . assert:
          case Repl.Outcome.Ran(_, _, _, _, _) => true
          case _                               => false

      test(m"a wildcard import of a session definition persists to a later line"):
        isolated:
          val repl = Opened(Repl())
          repl.interpret(t"object Foo { val n = 7 }")
          repl.interpret(t"import Foo.*")
          repl.interpret(t"n")

      . assert:
          case Repl.Outcome.Ran(_, _, _, _, _) => true
          case _                               => false

      test(m"/unimport removes an import so it is no longer in scope"):
        isolated:
          val repl = Opened(Repl())
          repl.interpret(t"import scala.collection.mutable.ListBuffer")
          val before = repl.interpret(t"ListBuffer(1, 2, 3)")
          repl.interpret(t"/unimport scala.collection.mutable.ListBuffer")
          (before, repl.interpret(t"ListBuffer(1, 2, 3)"))

      . assert:
          case (Repl.Outcome.Ran(_, _, _, _, _), Repl.Outcome.Rejected(_)) => true
          case _                                                           => false

      test(m"/unimport with no argument lists the removable imports"):
        isolated:
          val repl = Opened(Repl())
          repl.interpret(t"import scala.collection.mutable.ListBuffer")
          repl.interpret(t"/unimport")

      . assert:
          case Repl.Outcome.Ran(_, _, output, _, _) =>
            output.contains(t"scala.collection.mutable.ListBuffer")

          case _ =>
            false

      test(m"/unimport reports when no import matches the given tokens"):
        isolated:
          Opened(Repl()).interpret(t"/unimport nonsense.does.not.exist")

      . assert:
          case Repl.Outcome.Ran(_, _, output, _, _) => output.contains(t"No matching import")
          case _                                    => false

      test(m"/classpath lists the current classpath"):
        isolated:
          Opened(Repl()).interpret(t"/classpath")

      . assert:
          case Repl.Outcome.Ran(_, _, output, _, _) => output.contains(t"Classpath (")
          case _                                    => false

      // The scope an UNFINISHED line has opened (see `ScopeInspector`): what its next statement
      // would see. Rendered by name (where the user could write one) and type.
      def scopeText(bindings: List[Repl.ScopeBinding]): Text =
        bindings.map { b => t"${b.name.or(t"_")}: ${b.tpe}" }.join(t", ")

      test(m"an unfinished `unsafely:` block reports the contextual values it has introduced"):
        isolated:
          val repl = Opened(Repl())
          repl.react(0, t"import soundness.*")
          scopeText(repl.scopeAt(t"unsafely:\n  "))

      . assert: scope => scope.contains(t"Unsafe") && scope.contains(t"CanThrow[Exception]")

      test(m"an unfinished lambda reports its parameter by name and type"):
        isolated:
          Opened(Repl()).scopeAt(t"scala.List(1, 2).map { x =>\n  ")

      . assert:
          case Repl.ScopeBinding(name, tpe, false, _) :: Nil => name == t"x" && tpe == t"Int"
          case _                                             => false

      test(m"nested scopes report the innermost block's contextual values first"):
        isolated:
          val repl = Opened(Repl())
          repl.react(0, t"import soundness.*")
          repl.scopeAt(t"unsafely:\n  safely:\n    ").map(_.tpe)

      . assert: types =>
          types.head.let(_.contains(t"Diagnostics")).or(false) &&
            types.exists(_.contains(t"Unsafe"))

      test(m"a block's own definitions are in scope for its next statement"):
        isolated:
          val repl = Opened(Repl())
          repl.react(0, t"import soundness.*")
          scopeText(repl.scopeAt(t"unsafely:\n  val n = 42\n  "))

      . assert: scope => scope.contains(t"n: Int") && scope.contains(t"Unsafe")

      test(m"a complete single line opens no scope"):
        isolated:
          Opened(Repl()).scopeAt(t"1 + 2")

      . assert(_ == Nil)

      // A line submitted through `react` runs on a thread of its own, which `/interrupt` (here,
      // `Repl#interrupt`, which it calls) asks to stop. `submitted` runs the line on a thread and
      // interrupts it once it is running; its answer is the text of the reply.
      def replyText(reply: Repl.Reply): Text = reply match
        case Repl.Reply.Threw(_, _, _, _, _, _)             => t"threw: ${problemsOf(reply)}"
        case Repl.Reply.Ran(_, _, output, _, _, _, _, _, _) => t"ran: $output"
        case Repl.Reply.Rejected(_, _, _, _)                => t"rejected: ${problemsOf(reply)}"
        case _                                              => t"other"

      def interrupted(react: () => Repl.Reply, interrupt: () => Int): Text =
        val reply: java.util.concurrent.atomic.AtomicReference[Text] =
          java.util.concurrent.atomic.AtomicReference(t"unanswered")

        val submit: Runnable = caps.unsafe.unsafeAssumePure: () =>
          reply.set(replyText(react()))

        val submitting = new Thread(submit)
        submitting.setDaemon(true)
        submitting.start()
        var tries: Int = 0

        while interrupt() == 0 && tries < 1500 do
          Thread.sleep(20)
          tries += 1

        submitting.join(30000L)
        reply.get.nn

      test(m"a sleeping line is stopped by an interruption"):
        isolated:
          val repl = Opened(Repl())
          interrupted(() => repl.react(1, t"Thread.sleep(600000)"), () => repl.interrupt()(0))

      . assert: reply =>
          reply.starts(t"threw: ") && reply.contains(t"Interrupted") &&
            !reply.contains(t"not stopped")

      test(m"what an interrupted line defined is not in scope afterwards"):
        isolated:
          val repl = Opened(Repl())
          val line: Text = t"val slow: Int = { Thread.sleep(600000); 1 }"
          interrupted(() => repl.react(1, line), () => repl.interrupt()(0))
          replyText(repl.react(2, t"slow"))

      . assert(_.starts(t"rejected: "))

      // A line that takes no notice of the interruption cannot be stopped; it is answered as
      // interrupted all the same, and reported by the next `/interrupt`. The loop here ends when
      // the test says so, so that it does not spin for the rest of the suite.
      test(m"a line that ignores the interruption is left behind, and reported"):
        isolated:
          val repl = Opened(Repl())
          // The properties outlive the test in a JVM which runs the suite again.
          java.lang.System.clearProperty("flame.test.started")
          java.lang.System.clearProperty("flame.test.release")

          // The line says when it has begun, and is interrupted only then: an interruption which
          // arrives after the line is registered and before its thread starts stops it from ever
          // running, and leaves nothing behind to report.
          val begin: Text = t"""System.setProperty("flame.test.started", "yes")"""
          val waiting: Text = t"""System.getProperty("flame.test.release") == null"""
          val line: Text = t"while { $begin; $waiting } do ()"

          def interrupt(): Int =
            if java.lang.System.getProperty("flame.test.started") == null then 0
            else repl.interrupt()(0)

          try
            val reply: Text = interrupted(() => repl.react(1, line), () => interrupt())
            (reply.contains(t"has not stopped"), replyText(repl.react(2, t"/interrupt")))
          finally java.lang.System.setProperty("flame.test.release", "yes")

      . assert: (left, report) =>
          left && report.contains(t"Nothing is running; 1 line interrupted earlier has not stopped")

      test(m"/interrupt with nothing running says so"):
        isolated:
          replyText(Opened(Repl()).react(1, t"/interrupt"))

      . assert(_.contains(t"Nothing is running\n"))

      test(m"closing a session interrupts the line it is running"):
        isolated:
          val repl = Opened(Repl())

          def close(): Int =
            val lines: Int = repl.interrupt()(0)
            if lines > 0 then repl.close()
            lines

          interrupted(() => repl.react(1, t"Thread.sleep(600000)"), () => close())

      . assert(_.contains(t"Interrupted"))

      // A compile that crashes, or a probe that dies of an `Error`, may leave the compiler's
      // context half-updated: the warm session ends with it, and the next line opens another.
      test(m"a compiler session that has died is replaced by the next line"):
        isolated:
          val repl = Opened(Repl())
          repl.react(1, t"val kept = 20")
          val first: Boolean = repl.sabotage()
          val next: Text = replyText(repl.react(2, t"kept + 1"))
          (first, next.starts(t"ran: "), repl.sabotage())

      . assert(_ == (true, true, true))

      // `Out.println` needs a `Stdio`; the REPL supplies one ambiently (see `ReplStdio`), writing
      // to the run's captured stdout exactly as `println` does. Experimental mode, as any use of a
      // Soundness definition needs.
      test(m"Out.println prints without a Stdio import"):
        isolated:
          val repl = Opened(Repl())
          repl.react(0, t"/set experimental")
          repl.react(0, t"import soundness.*")
          repl.interpret(t"Out.println(t\"ambient stdio\")")

      . assert:
          case Repl.Outcome.Ran(_, _, output, _, _) => output.contains(t"ambient stdio")
          case _                                    => false

      // The ambient one is a `Stdio.Provider`, found only when no `Stdio` is in lexical scope, so
      // a user's own import is never ambiguous with it and simply takes over.
      test(m"a user-imported Stdio takes precedence over the ambient one"):
        isolated:
          val repl = Opened(Repl())
          repl.react(0, t"/set experimental")
          repl.react(0, t"import soundness.*")
          repl.react(1, t"import stdios.muteStdio")
          repl.interpret(t"Out.println(t\"silenced\")")

      . assert:
          case Repl.Outcome.Ran(_, _, output, _, _) => !output.contains(t"silenced")
          case _                                    => false

      test(m"a user-defined Stdio on an earlier line takes precedence over the ambient one"):
        isolated:
          val repl = Opened(Repl())
          repl.react(0, t"/set experimental")
          repl.react(0, t"import soundness.*")
          repl.react(1, t"given quiet: Stdio = stdios.muteStdio")
          repl.interpret(t"Out.println(t\"silenced\")")

      . assert:
          case Repl.Outcome.Ran(_, _, output, _, _) => !output.contains(t"silenced")
          case _                                    => false

      // The product of two quantities is typed by a `transparent inline given`, which is not a
      // stable path, so the line's type is a member selected from a skolem: `?1.Result`. It is
      // shown as what that member aliases, and the binding is named from it.
      def binding(outcome: Repl.Outcome): Text = outcome match
        case Repl.Outcome.Ran(_, _, _, name, tpe) =>
          t"${name.or(t"?")}: ${tpe.let(_.text).or(t"?")}"

        case other =>
          t"did not run"

      test(m"a product of two quantities shows its units, not `<unknown>`"):
        isolated:
          val repl = Opened(Repl())
          repl.react(0, t"/set experimental")
          repl.react(0, t"import soundness.*")
          binding(repl.interpret(t"Foot*Foot"))

      . assert(_ == t"quantity: Quantity[Feet[2]]")

      test(m"a product of a number and two quantities shows its units"):
        isolated:
          val repl = Opened(Repl())
          repl.react(0, t"/set experimental")
          repl.react(0, t"import soundness.*")
          binding(repl.interpret(t"8*Foot*Foot"))

      . assert(_ == t"quantity: Quantity[Feet[2]]")

      // `soundness.*` brings `infix type of` into scope, so the refinement it expands to is
      // written with it, as the user would write it.
      test(m"a refined type is written with an infix alias which a wildcard import brings in"):
        isolated:
          val repl = Opened(Repl())
          repl.react(0, t"/set experimental")
          repl.react(0, t"import soundness.*")
          binding(repl.interpret(t"x\"<foo/>\""))

      . assert(_.ends(t": Xml of \"foo\""))

      // … and only then: with `of` not in scope, the same type stays a refinement.
      test(m"a refined type stays a refinement where no infix alias for it is in scope"):
        isolated:
          val repl = Opened(Repl())
          repl.react(0, t"/set experimental")
          repl.react(0, t"import xylophone.*")
          binding(repl.interpret(t"x\"<foo/>\""))

      . assert(_.ends(t": Xml { type Topic = \"foo\" }"))

      def diagnostics(reply: Repl.Reply): Text = reply match
        case rejected: Repl.Reply.Rejected => problemsOf(rejected)
        case _                             => t""

      test(m"a type-error diagnostic renders types via stenography, abbreviated to `Int`"):
        isolated:
          diagnostics(Opened(Repl()).react(0, t"val n: Int = \"hello\""))

      . assert: diag => diag.contains(t"Int") && !diag.contains(t"scala.Int")

      test(m"a type-error diagnostic abbreviates a session-imported type to its simple name"):
        isolated:
          val repl = Opened(Repl())
          repl.react(0, t"import scala.collection.mutable.ListBuffer")
          diagnostics(repl.react(1, t"val b: ListBuffer[Int] = \"no\""))

      . assert: diag => diag.contains(t"ListBuffer[Int]") && !diag.contains(t"mutable.ListBuffer")

      // `soundness.Json` is `export jacinta.Json`, so the compiler names the type `jacinta.Json`;
      // the reifier resolves the prelude's exports so it abbreviates as the user wrote it.
      test(m"a type reached through a prelude's export abbreviates to its leaf name"):
        isolated:
          val repl = Opened(Repl())
          repl.react(0, t"import soundness.*")
          diagnostics(repl.react(1, t"val j: Json = 1"))

      . assert: diag => diag.contains(t"Json") && !diag.contains(t"jacinta.Json")

      // Soundness's missing-given advice (frontier's `explainMissingContext`, reached through
      // `import soundness.*`) replaces the compiler's own "no given instance" message only when
      // the line is compiled with the fork's `-Zdiagnostic-givens`, and only when frontier is on
      // the session classpath — so this guards both.
      test(m"a missing given is explained with Soundness's advice, naming candidate givens"):
        isolated:
          val repl = Opened(Repl())
          repl.react(0, t"import soundness.*")
          diagnostics(repl.react(1, t"summon[rudiments.DecimalConverter]"))

      . assert: diag => diag.contains(t"decimalConverters.javaDecimalConverter")

      // With somewhere for the advice to go, the rejection does not wait for it: the plain
      // rejection is the reply, announced by a `Diagnosing` and an `Advising`, and the advice
      // follows as an `Advised`.
      test(m"a missing given is rejected at once, its advice following"):
        isolated:
          val repl = Opened(Repl())
          val lock = Mutex()
          var pushed: List[Repl.Reply] = Nil
          repl.react(0, t"import soundness.*")

          val reply =
            repl.react
              ( 1,
                t"summon[rudiments.DecimalConverter]",
                onPush = { reply => lock { pushed = reply :: pushed } } )

          var waited: Int = 0

          def advised: Boolean =
            lock(pushed.exists { case _: Repl.Reply.Advised => true; case _ => false })

          while !advised && waited < 120000 do
            snooze(50*Milli(Second))
            waited += 50

          (diagnostics(reply), lock(pushed.reverse))

      . assert:
          case
            ( plain,
              Repl.Reply.Diagnosing(1) :: Repl.Reply.Advising(1) ::
                (advised @ Repl.Reply.Advised(1, _, _, _)) :: Nil ) =>
            plain.contains(t"No given instance of type") && !plain.contains(t"resolving") &&
              problemsOf(advised).contains(t"resolving")

          case _ =>
            false

      // A line that fails to compile is announced the moment its failure is known, before its
      // diagnostics are rendered; a line that compiles pushes nothing.
      test(m"a rejection is announced by a Diagnosing push, and a success pushes nothing"):
        isolated:
          val repl = Opened(Repl())
          val lock = Mutex()
          var pushed: List[Repl.Reply] = Nil
          val sink: Repl.Reply => Unit = reply => lock { pushed = reply :: pushed }
          val rejected = repl.react(3, t"val wrong: Int = \"text\"", onPush = sink)
          val afterRejection: List[Repl.Reply] = lock(pushed.reverse)
          lock { pushed = Nil }
          val ran = repl.react(4, t"1 + 1", onPush = sink)
          (rejected, afterRejection, ran, lock(pushed))

      . assert:
          case (_: Repl.Reply.Rejected, Repl.Reply.Diagnosing(3) :: Nil, _: Repl.Reply.Ran, Nil) =>
            true

          case _ =>
            false

      // The type of a `val` and the signature of a `def` are probed only after the line has
      // compiled, and are still shown; a rejected definition still reports its error.
      test(m"a val and a def show their type once compiled, and a failing one is rejected"):
        isolated:
          val repl = Opened(Repl())
          val value = repl.react(0, t"val xs = List(1, 2, 3)")
          val method = repl.react(1, t"def twice(n: Int) = n*2")
          val badValue = repl.react(2, t"val bad: Int = undefinedName")
          val badMethod = repl.react(3, t"def bad: Int = undefinedName")
          (value, method, badValue, badMethod)

      . assert:
          case
            ( Repl.Reply.Ran(_, _, _, tpe: Repl.TypeText, name: Text, _, _, _, _),
              Repl.Reply.Ran(_, _, output, _, _, _, _, _, _),
              Repl.Reply.Rejected(_, _, _, _),
              Repl.Reply.Rejected(_, _, _, _) ) =>
            name == t"xs" && tpe.text.contains(t"List[") &&
              output.contains(t"twice(n: Int): Int")

          case _ =>
            false

      val reinjections: List[(Text, Text)] =
        List
          ( (t"import soundness.{explainMissingContext as _, *}", t"import soundness.{*}"),
            ( t"import soundness.{explainMissingContext as _, given, *}",
              t"import soundness.{given, *}" ),
            (t"import soundness.Json", t"import soundness.Json"),
            (t"import other.*", t"import other.*") )

      test
        ( m"a wildcard import of soundness is re-injected without the advice, " +
          m"and restored for it" ):

        List
          ( t"import soundness.*",
            t"import soundness.{given, *}",
            t"import soundness.Json",
            t"import other.*" )

        . map: statement => (Repl.unadvised(statement), Repl.advised(Repl.unadvised(statement)))

      . assert(_ == reinjections)

      // The catch-all must not intrude on ordinary code: implicit searches the compiler retries
      // after inference (`join`'s element type, `flatMap`'s reshaping) must still resolve.
      // ASPIRATIONAL: with frontier on the classpath, a bare `join` (whose `element`/`textual`
      // type parameters are fixed by the `Joinable.Source` given it finds) resolves that given at
      // `Any` and then fails on `Any is Textual` — with or without `-Zdiagnostic-givens`. This is
      // frontier's catch-all satisfying a search made before inference has run; reported upstream.
      aspirationally:
        test(m"a bare join over mapped elements still resolves with the advice in scope"):
          isolated:
            val repl = Opened(Repl())
            repl.react(0, t"/set experimental")
            repl.react(1, t"import soundness.*")
            repl.interpret(t"List(t\"a\", t\"b\").map(_.upper).join")

        . assert:
            case Repl.Outcome.Ran(_, value, _, _, _) =>
              shown(value).let(_.contains(t"AB")).or(false)
            case _                                   => false

      // Through the umbrella, `List` is Soundness's own (since 0.74.0), which renders as `[…]`.
      test(m"flatMap still resolves with the advice in scope"):
        isolated:
          val repl = Opened(Repl())
          repl.react(0, t"/set experimental")
          repl.react(1, t"import soundness.*")
          repl.interpret(t"List(1, 2).flatMap { n => List(n, n) }")

      . assert:
          // A list is exhibited as a listing, an item to a line.
          case Repl.Outcome.Ran(_, value, _, _, _) =>
            shown(value).let(_.lines.map(_.trim) == List(t"• 1", t"• 1", t"• 2", t"• 2")).or(false)

          case _ =>
            false

      // The wrapper objects (`rs$line$N`, in the empty package) are session bookkeeping: no
      // rendering the user sees may name them — not the result line's type, a `def`'s signature, a
      // diagnostic, nor a completion signature.
      test(m"a session-defined type renders as the user wrote it, without the wrapper object"):
        isolated:
          val repl = Opened(Repl())
          repl.interpret(t"object Foo { object Bar }")
          repl.interpret(t"Foo.Bar")

      . assert:
          case Repl.Outcome.Ran(_, _, _, _, tpe) => tpe.let(_.text) == t"Foo.Bar.type"
          case _                                 => false

      test(m"an object's result binds a name from the object, not from the `.type` suffix"):
        isolated:
          val repl = Opened(Repl())
          repl.interpret(t"object Foo { object Bar }")
          repl.interpret(t"Foo.Bar")

      . assert:
          case Repl.Outcome.Ran(_, _, _, name, _) => name == t"bar"
          case _                                  => false

      // A refinement, like a type argument or a capture set, decorates a base type without changing
      // which type it is, so the binding is still named after what it refines.
      test(m"a refined type binds a name from the type it refines"):
        isolated:
          Opened(Repl()).interpret(t"\"\".asInstanceOf[String { type Foo = Any }]")

      . assert:
          case Repl.Outcome.Ran(_, _, _, name, _) => name == t"string"
          case _                                  => false

      // An infix type ALIAS does not name a type — Soundness's `X is Y` expands to `Y { type Self =
      // X }`, so the binding is named after the trait on the right, not after `is`.
      test(m"an infix `is` type binds a name from the trait, not from the alias"):
        isolated:
          val repl = Opened(Repl())
          repl.interpret(t"infix type is[S, T] = T { type Self = S }")
          repl.interpret(t"trait Barable { type Self }")
          repl.interpret(t"null.asInstanceOf[Int is Barable]")

      . assert:
          case Repl.Outcome.Ran(_, _, _, name, _) => name == t"barable"
          case _                                  => false

      // `by`/`in` qualify what is already to their left, so they step left and reach the same `is`.
      test(m"a qualified infix type binds a name from the trait it qualifies"):
        isolated:
          val repl = Opened(Repl())
          repl.interpret(t"infix type is[S, T] = T { type Self = S }")
          repl.interpret(t"infix type by[T, R] = T { type Operand = R }")
          repl.interpret(t"trait Barable { type Self; type Operand }")
          repl.interpret(t"null.asInstanceOf[Int is Barable by String]")

      . assert:
          case Repl.Outcome.Ran(_, _, _, name, _) => name == t"barable"
          case _                                  => false

      // An expression line is bound as a `final val`, so a constant keeps its singleton type rather
      // than being widened by the REPL's own binding — `42` is a `42`, not an `Int`.
      test(m"an integer literal reports its singleton type"):
        isolated:
          Opened(Repl()).interpret(t"42")

      . assert:
          case Repl.Outcome.Ran(_, _, _, _, tpe) => tpe.let(_.text) == t"42"
          case _                                 => false

      test(m"a string literal reports its singleton type"):
        isolated:
          Opened(Repl()).interpret(t"\"hello\"")

      . assert:
          case Repl.Outcome.Ran(_, _, _, _, tpe) => tpe.let(_.text) == t"\"hello\""
          case _                                 => false

      // A singleton also reports the type it widens to, which the front-ends show dimmed after a
      // `<:` — the result IS a `42`, and a `42` is an `Int`.
      test(m"a singleton type carries the base type it widens to"):
        isolated:
          Opened(Repl()).interpret(t"42")

      . assert:
          case Repl.Outcome.Ran(_, _, _, _, tpe) => tpe.let(_.base) == t"Int"
          case _                                 => false

      test(m"a non-singleton type carries no base type"):
        isolated:
          Opened(Repl()).interpret(t"List(1, 2)")

      . assert:
          case Repl.Outcome.Ran(_, _, _, _, tpe) => tpe.let(_.base).absent
          case _                                 => false

      // …but the NAME comes from the widened type, since `42` is not one an identifier can be made
      // from — so precision in the type costs nothing in the naming.
      test(m"a singleton-typed result is still named from its widened base type"):
        isolated:
          Opened(Repl()).interpret(t"42")

      . assert:
          case Repl.Outcome.Ran(_, _, _, name, _) => name == t"int"
          case _                                  => false

      // The REPL reports only the widening the USER's code performs: an ordinary `val` widens, so
      // this stays `Int` — it is the probe's own widening that was misinformation.
      test(m"a plain `val` of a constant still reports the widened type"):
        isolated:
          Opened(Repl()).interpret(t"val n = 40 + 2")

      . assert:
          case Repl.Outcome.Ran(_, _, _, _, tpe) => tpe.let(_.text) == t"Int"
          case _                                 => false

      test(m"a `val` annotated with a singleton type reports that type"):
        isolated:
          Opened(Repl()).interpret(t"val n: 42 = 42")

      . assert:
          case Repl.Outcome.Ran(_, _, _, _, tpe) => tpe.let(_.text) == t"42"
          case _                                 => false

      test(m"a `def` returning a session-defined type shows no wrapper object in its signature"):
        isolated:
          val repl = Opened(Repl())
          repl.interpret(t"object Foo { class Baz }")
          repl.interpret(t"def make = new Foo.Baz")

      . assert:
          case Repl.Outcome.Ran(_, _, output, _, _) =>
            output.contains(t"def make: Foo.Baz") && !output.contains(t"rs$$line$$")

          case _ => false

      test(m"a diagnostic naming a session-defined type shows no wrapper object"):
        isolated:
          val repl = Opened(Repl())
          repl.react(0, t"object Foo { object Bar }")
          diagnostics(repl.react(1, t"val n: Int = Foo.Bar"))

      . assert: diag => diag.contains(t"Foo.Bar.type") && !diag.contains(t"rs$$line$$")

      test(m"the wrapper object renders as a subscripted line, in either spelling"):
        List(t"rs$$line$$3$$", t"rs$$line$$12.foo", t"rs#line₃#", t"rs#line₃#Foo#", t"rs#line₃# . f()", t"plain")
        . map(Names.wrapper(_))

      . assert(_ == List(t"line₃", t"line₁₂.foo", t"line₃", t"line₃#Foo#", t"line₃ . f()", t"plain"))

      test(m"a JVM name is demangled by digression's rules, the wrapper by Flame's"):
        (Names.rewrite(t"foo$$default$$1", true), Names.rewrite(t"rs$$line$$3$$$$anon$$1"))

      . assert(_ == (t"fooδ₁()", t"line₃#α₁"))

      test(m"a bytecode listing, as plain text, names no wrapper object"):
        isolated:
          Opened(Repl()).interpret(t"/bytecode def fib(n: Int): Int = if n < 2 then n else fib(n - 1)")

      . assert:
          case Repl.Outcome.Ran(_, value, _, _, _) =>
            val listing: Text = shown(value).or(t"")
            listing.contains(t"fib()") && !listing.contains(t"rs$$line$$")

          case _ => false

      test(m"a completion signature shows no wrapper object"):
        isolated:
          val repl = Opened(Repl())
          repl.interpret(t"object Foo { object Bar { def hi = 42 }; def make = Bar }")
          repl.completionsAt(t"Foo.mak", 7)

      . assert: items =>
          items.exists(_.name == t"make") && items.all(!_.signature.contains(t"rs$$line$$"))

      // Completions take tickets: of two overlapping requests, whichever took the later ticket
      // gets its items, and the other, if superseded before its turn, yields nothing rather
      // than a second compile (see `Repl.completionTickets`). Which is which depends on
      // scheduling, so each answer is either empty or right, and at least one is right.
      test(m"of two overlapping completions, the later yields its items"):
        isolated:
          val repl = Opened(Repl())
          repl.interpret(t"object Foo { def make = 1; def mend = 2 }")
          val first = async(repl.completionsAt(t"Foo.m", 5))
          val second = repl.completionsAt(t"Foo.me", 6)
          (first.await(), second)

      . assert: (first, second) =>
          (first.nil || first.exists(_.name == t"make")) &&
            (second.nil || second.exists(_.name == t"mend")) &&
            !(first.nil && second.nil)

      test(m"a submission is not delayed by a stream of completions"):
        isolated:
          val repl = Opened(Repl())
          repl.interpret(t"object Foo { def make = 1 }")
          val probe1 = async(repl.completionsAt(t"Foo.ma", 6))
          val probe2 = async(repl.completionsAt(t"Foo.mak", 7))
          val probe3 = async(repl.completionsAt(t"Foo.make", 8))
          val reply = repl.react(0, t"Foo.make + 1")
          probe1.await(); probe2.await(); probe3.await()
          reply

      . assert:
          case reply: Repl.Reply.Ran => valueOf(reply).or(t"").contains(t"2")
          case _                     => false

      test(m"/classload reports a nonexistent path"):
        isolated:
          Opened(Repl()).interpret(t"/classload /no/such/directory/lib.jar")

      . assert:
          case Repl.Outcome.Ran(_, _, output, _, _) => output.contains(t"No such file or directory")
          case _                                    => false

      test(m"/classload adds an entry that /classpath then shows"):
        isolated:
          val repl = Opened(Repl())
          repl.interpret(t"/classload /usr")
          repl.interpret(t"/classpath")

      . assert:
          case Repl.Outcome.Ran(_, _, output, _, _) => output.contains(t"/usr")
          case _                                    => false

      // The jar this suite runs from — the test assembly — re-bundles the scala library, Soundness
      // and flame itself, so `/classload`ing it duplicates the whole base classpath. A line is run
      // BEFORE the classload so that the parent has already resolved classes for this session's
      // loader; a later line must still take its classes from the parent, not from the jar, or
      // the JVM rejects the mix as a loader constraint violation (`ReplLoader`).
      def duplicateJar: Text =
        val location = classOf[Repl[?]].getProtectionDomain.nn.getCodeSource.nn.getLocation.nn
        java.io.File(location.toURI).getPath.nn.tt

      test(m"/classload of a jar duplicating the base classpath does not break later lines"):
        isolated:
          val repl = Opened(Repl())
          repl.interpret(t"1 + 1")
          repl.interpret(t"/classload $duplicateJar")
          repl.interpret(t"List(1, 2, 3).map(_ + 1)")

      . assert:
          case Repl.Outcome.Ran(_, value, _, _, _) => shown(value).or(t"").contains(t"2, 3, 4")
          case _                                   => false

      test(m"a class a /classload'ed jar duplicates still comes from the base classpath"):
        isolated:
          val repl = Opened(Repl())
          repl.interpret(t"/classload $duplicateJar")
          repl.interpret(t"classOf[Function1[?, ?]].getClassLoader.toString")

      . assert:
          case Repl.Outcome.Ran(_, value, _, _, _) => !shown(value).or(t"").contains(t"ReplLoader")
          case _                                   => false

      test(m"a redefined object still shadows its predecessor after a /classload"):
        isolated:
          val repl = Opened(Repl())
          repl.interpret(t"/classload $duplicateJar")
          repl.interpret(t"object Foo { def x = 1 }")
          repl.interpret(t"Foo.x")
          repl.interpret(t"object Foo { def x = 2 }")
          repl.interpret(t"Foo.x")

      . assert:
          case Repl.Outcome.Ran(_, value, _, _, _) => shown(value).or(t"").contains(t"2")
          case _                                   => false

      // A line imports only the earlier lines it could need (see `Repl#historyImports`): those
      // that define a name it mentions, and those whose definitions it might use unnamed or that
      // reflection does not see. Each of these is a line which needs an earlier one in a way that
      // mentioning one of its reflected members does not account for.
      test(m"a line uses a given of an earlier line that it does not name"):
        isolated:
          val repl = Opened(Repl())
          repl.interpret(t"case class Box(n: Int)")
          repl.interpret(t"given boxOrder: scala.math.Ordering[Box] = scala.math.Ordering.by(_.n)")
          repl.interpret(t"val unrelated = 0")
          repl.interpret(t"List(Box(2), Box(1)).sorted.head.n")

      . assert:
          case Repl.Outcome.Ran(_, value, _, _, _) => shown(value).or(t"").contains(t"1")
          case _                                   => false

      test(m"a line uses a type alias of an earlier line"):
        isolated:
          val repl = Opened(Repl())
          repl.interpret(t"type Count = Int")
          repl.interpret(t"val unrelated = 0")
          repl.interpret(t"val count: Count = 41")
          repl.interpret(t"count + 1")

      . assert:
          case Repl.Outcome.Ran(_, value, _, _, _) => shown(value).or(t"").contains(t"42")
          case _                                   => false

      test(m"a line uses an inline method of an earlier line"):
        isolated:
          val repl = Opened(Repl())
          repl.interpret(t"inline def twice(n: Int): Int = n*2")
          repl.interpret(t"val unrelated = 0")
          repl.interpret(t"twice(21)")

      . assert:
          case Repl.Outcome.Ran(_, value, _, _, _) => shown(value).or(t"").contains(t"42")
          case _                                   => false

      test(m"a line uses a name of an earlier line that reflection does not report"):
        isolated:
          val repl = Opened(Repl())
          repl.interpret(t"val a$$b = 41")
          repl.interpret(t"val unrelated = 0")
          repl.interpret(t"a$$b + 1")

      . assert:
          case Repl.Outcome.Ran(_, value, _, _, _) => shown(value).or(t"").contains(t"42")
          case _                                   => false

      test(m"a line sees the latest of a name's definitions among lines it does not mention"):
        isolated:
          val repl = Opened(Repl())
          repl.interpret(t"val x = 1")
          repl.interpret(t"val y = 40")
          repl.interpret(t"val unrelated = 0")
          repl.interpret(t"val x = 2")
          repl.interpret(t"x + y")

      . assert:
          case Repl.Outcome.Ran(_, value, _, _, _) => shown(value).or(t"").contains(t"42")
          case _                                   => false

      test(m"a request's id is the one its reply must echo"):
        Repl.requestId(Repl.Request.Submit(7, t"1"))

      . assert(_ == 7)

      // Whole-line `/classload <path>` candidates, at least one of them a directory (e.g. /usr/ or
      // /bin/).
      test(m"/classload tab-completion lists filesystem entries as whole-line candidates"):
        isolated:
          val partial: Text = t"/classload /"
          Opened(Repl()).completionsAt(partial, partial.length)

      . assert: items =>
          !items.nil && items.all(_.name.starts(t"/classload /")) && items.exists(_.name.ends(t"/"))

      test(m"a keyword tab-completion ends with a space"):
        isolated:
          Opened(Repl()).completionsAt(t"va", 2)

      . assert: items =>
          val keywords = items.filter(_.kind == t"keyword")
          keywords.exists(_.name == t"val ") && keywords.all(_.name.ends(t" "))

      test(m"a given declared on one line is in scope on a later line"):
        isolated:
          val repl = Opened(Repl())
          repl.interpret(t"given Int = 42")
          repl.interpret(t"summon[Int]")

      . assert:
          case Repl.Outcome.Ran(_, value, _, _, _) => shown(value) == t"42"
          case _                                   => false

      test(m"a persisted given resolves a later `using` parameter"):
        isolated:
          val repl = Opened(Repl())
          repl.interpret(t"given Int = 7")
          repl.interpret(t"def double(using n: Int) = n*2")
          repl.interpret(t"double")

      . assert:
          case Repl.Outcome.Ran(_, value, _, _, _) => shown(value) == t"14"
          case _                                   => false

      test(m"a `val` definition shows its name, value and type"):
        isolated:
          Opened(Repl()).interpret(t"val x = 40 + 2")

      . assert:
          case Repl.Outcome.Ran(_, value, _, name, tpe) =>
            shown(value) == t"42" && name == t"x" && tpe.let(_.text) == t"Int"

          case _ => false

      // `List(1, 2, 3)` in a REPL line is the STDLIB list (the REPL compiles user code with the
      // ordinary predef), which has no `Inspectable` instance since Soundness #1693 moved the
      // collection instances onto the prelude's opaque types — so it renders through
      // the exhibit's `toString` fallback, as `List(1, 2, 3)` rather than the old `[1, 2, 3]`.
      test(m"a `var` definition shows its name, value and type"):
        isolated:
          Opened(Repl()).interpret(t"var y = List(1, 2, 3)")

      . assert:
          case Repl.Outcome.Ran(_, value, _, name, _) =>
            shown(value) == t"List(1, 2, 3)" && name == t"y"
          case _                                       => false

      test(m"a `val` definition still persists for later lines"):
        isolated:
          val repl = Opened(Repl())
          repl.interpret(t"val x = 40 + 2")
          repl.interpret(t"x + 1")

      . assert:
          case Repl.Outcome.Ran(_, value, _, _, _)  => shown(value) == t"43"
          case _                                    => false

      test(m"a `lazy val` shows its type without being forced"):
        isolated:
          val repl = Opened(Repl())
          repl.interpret(t"var forced = false")
          repl.interpret(t"lazy val z = { forced = true; 99 }")
          repl.interpret(t"forced")

      . assert:
          case Repl.Outcome.Ran(_, value, _, _, _)  => shown(value) == t"false"
          case _                                    => false

      test(m"a `def` shows its signature with the written return type, uninvoked"):
        isolated:
          Opened(Repl()).interpret(t"def f(a: Int, b: String): String = b*a")

      . assert:
          case Repl.Outcome.Ran(_, _, output, _, _) =>
            output.trim == t"def f(a: Int, b: String): String"

          case _ =>
            false

      test(m"a `def` with an omitted return type shows the inferred one"):
        isolated:
          Opened(Repl()).interpret(t"def g(n: Int) = n + 1")

      . assert:
          case Repl.Outcome.Ran(_, _, output, _, _)  => output.trim == t"def g(n: Int): Int"
          case _                                     => false

      test(m"/set experimental enables experimental definitions"):
        isolated:
          val repl = Opened(Repl())
          repl.interpret(t"@scala.annotation.experimental def ex = 1")
          val before = repl.interpret(t"ex")
          repl.interpret(t"/set experimental")
          (before, repl.interpret(t"ex"))

      . assert:
          case (Repl.Outcome.Rejected(_), Repl.Outcome.Ran(_, _, _, _, _)) => true
          case _                                                           => false

      test(m"completions are offered for a member prefix"):
        isolated:
          val code = t"List(1, 2, 3).ma"
          Opened(Repl()).completionsAt(code, code.length).map(_.name)

      . assert(_.has(t"map"))

      test(m"a member completion carries its owner-qualified name"):
        isolated:
          val code = t"List(1, 2, 3).lengthCompa"
          Opened(Repl()).completionsAt(code, code.length).filter(_.name == t"lengthCompare")
          . map(_.qualified)

      . assert(_.has(t"scala.collection.immutable.List#lengthCompare"))

      test(m"a command completion has no qualified name"):
        isolated:
          Opened(Repl()).completionsAt(t"/tas", 4).map(_.qualified)

      . assert(_.all(_.absent))

      test(m"completions are offered inside a definition's right-hand side"):
        isolated:
          val code = t"def foo() = System.o"
          Opened(Repl()).completionsAt(code, code.length).map(_.name)

      . assert(_.has(t"out"))

      test(m"completions are offered inside a val's right-hand side"):
        isolated:
          val code = t"val xs = List(1, 2, 3).ma"
          Opened(Repl()).completionsAt(code, code.length).map(_.name)

      . assert(_.has(t"map"))

      test(m"completions see the session's imports for a first-token prefix"):
        isolated:
          val repl = Opened(Repl())
          repl.interpret(t"import scala.collection.mutable.ListBuffer")
          repl.completionsAt(t"ListB", 5).map(_.name)

      . assert(_.has(t"ListBuffer"))

      test(m"completions work in import position"):
        isolated:
          val code = t"import sca"
          Opened(Repl()).completionsAt(code, code.length).map(_.name)

      . assert(_.has(t"scala"))

      test(m"slash-command lines complete against the engine's commands"):
        isolated:
          val code = t"/set ex"
          Opened(Repl()).completionsAt(code, code.length).map(_.name)

      . assert(_.has(t"/set experimental"))

      test(m"/s offers /set once, not one entry per setting"):
        isolated:
          val code = t"/s"
          Opened(Repl()).completionsAt(code, code.length).map(_.name)

      . assert: names => names.has(t"/set ") && !names.has(t"/set async")

      test(m"/set followed by a space offers its subcommands as settings"):
        isolated:
          val code = t"/set "
          Opened(Repl()).completionsAt(code, code.length)

      . assert: items =>
          items.map(_.name).has(t"/set async") && items.map(_.name).has(t"/set experimental") &&
            items.all(_.kind == t"setting")

      test(m"a new definition invalidates the cached member completions"):
        isolated:
          val repl = Opened(Repl())
          repl.completionsAt(t"z9.le", 5)        // z9 undefined: caches an empty member list
          repl.interpret(t"val z9 = \"hi\"")      // defining z9 must drop the stale cache
          repl.completionsAt(t"z9.le", 5).map(_.name)

      . assert(_.has(t"length"))

      // Keyword completion is position-classified by prophesy's corpus-derived pattern tree
      // (`Repl.keywordCompletions` via `Lexis.context`/`ScalaKeywords.pattern` — no compiler).
      test(m"`val`/`var` are keyword completions at a statement start"):
        Repl.keywordCompletions(t"va", 2)._1.map(_.name)

      . assert(_ == List(t"val", t"var"))

      test(m"`import` is a keyword completion at the start of a line"):
        Repl.keywordCompletions(t"imp", 3)._1.map(_.name)

      . assert(_.has(t"import"))

      test(m"`match` is offered after a member-selection dot (`expr.match` is valid Scala 3)"):
        Repl.keywordCompletions(t"List(1).ma", 10)._1.map(_.name)

      . assert(_ == List(t"match"))

      test(m"`match` is offered directly after a value (`List(1)match` tokenizes as a keyword)"):
        Repl.keywordCompletions(t"List(1)ma", 9)._1.map(_.name)

      . assert(_ == List(t"match"))

      test(m"a value followed by a space is an infix receiver"):
        harlequin.Fragment.infixBase(t"List(1) ma", 10)._1

      . assert(_ == t"List(1).")

      test(m"a value with no trailing space is not an infix receiver"):
        harlequin.Fragment.infixBase(t"List(1)ma", 9)._1

      . assert(_ == Unset)

      test(m"a name after `val` is not an infix receiver"):
        harlequin.Fragment.infixBase(t"val x ", 6)._1

      . assert(_ == Unset)

      test(m"a soft modifier offers a follow-set, not the whole definition list"):
        Repl.keywordCompletions(t"transparent ", 12)._1.map(_.name)

      . assert: names => names.has(t"inline") && names.has(t"trait") && !names.has(t"import")

      test(m"`inline` offers def/given/val (and inline-if/match)"):
        Repl.keywordCompletions(t"inline ", 7)._1.map(_.name)

      . assert: names =>
          List(t"def", t"given", t"val", t"if", t"match").all: (word: Text) => names.has(word)

      test(m"`with` is not offered after a type ascription `:`"):
        Repl.keywordCompletions(t"val x: w", 8)._1

      . assert(_ == Nil)

      test(m"`with` is offered in a template header after the parent type"):
        Repl.keywordCompletions(t"class A extends B w", 19)._1.map(_.name)

      . assert(_ == List(t"with"))

      test(m"definition keywords are not offered in expression position"):
        Repl.keywordCompletions(t"1 + va", 6)._1

      . assert(_ == Nil)

      test(m"`new` is offered at a statement start"):
        Repl.keywordCompletions(t"n", 1)._1.map(_.name)

      . assert(_.has(t"new"))

      test(m"`using` is offered inside a parameter list"):
        Repl.keywordCompletions(t"def f(u", 7)._1.map(_.name)

      . assert(_ == List(t"using"))

      test(m"a parameter list expects a fresh name, suppressing member completions"):
        Repl.keywordCompletions(t"def f(u", 7)._2

      . assert(_ == true)

      test(m"a binding position (`val x`) expects a fresh name"):
        Repl.keywordCompletions(t"val x", 5)._2

      . assert(_ == true)

      test(m"a method-call argument is not a parameter position"):
        Repl.keywordCompletions(t"foo(v", 5)._1

      . assert(_ == Nil)

      test(m"the Scala 2 `implicit` keyword is not offered"):
        Repl.keywordCompletions(t"impl", 4)._1

      . assert(_ == Nil)

      test(m"`do` is offered after a `while` condition (Scala 3 while-do)"):
        Repl.keywordCompletions(t"while true d", 12)._1.map(_.name)

      . assert(_ == List(t"do"))

      // `incomplete` decides whether Enter continues onto a new line or submits. The
      // verdict is reliable for well-formed input (the cases below); malformed, non-prefix
      // input may go either way (Shift+Enter always submits).
      test(m"a trailing operator is an incomplete continuation"):
        Repl.incomplete(t"1 +")

      . assert(_ == true)

      test(m"an unclosed brace is an incomplete continuation"):
        Repl.incomplete(t"List(1).map { x =>")

      . assert(_ == true)

      test(m"a binding with no right-hand side is an incomplete continuation"):
        Repl.incomplete(t"val x =")

      . assert(_ == true)

      test(m"a complete expression is ready to submit"):
        Repl.incomplete(t"List(1).map(_ + 1)")

      . assert(_ == false)

      test(m"a complete definition is ready to submit"):
        Repl.incomplete(t"val x = 40")

      . assert(_ == false)

      test(m"blank input is not a continuation"):
        Repl.incomplete(t"   ")

      . assert(_ == false)

      test(m"an expression result carries its value and type"):
        isolated:
          Opened(Repl()).react(0, t"1 + 1")

      . assert:
          case reply: Repl.Reply.Ran => valueOf(reply) == t"2" && reply.tpe.present
          case _                     => false

      test(m"a Unit result shows neither a value nor a type"):
        isolated:
          Opened(Repl()).react(0, t"println(\"hi\")")

      . assert:
          case reply: Repl.Reply.Ran => valueOf(reply).absent && reply.tpe.absent
          case _                     => false

      test(m"an import produces no result value"):
        isolated:
          Opened(Repl()).react(0, t"import scala.collection.mutable.*")

      . assert:
          case reply: Repl.Reply.Ran => valueOf(reply).absent && reply.tpe.absent
          case _                     => false

      test(m"a type error is reported as Rejected with notices"):
        isolated:
          Opened(Repl()).interpret(t"val n: Int = \"forty\"")

      . assert:
          case Repl.Outcome.Rejected(notices) => !notices.nil
          case _                              => false

      test(m"a runtime exception is reported as Threw"):
        isolated:
          Opened(Repl()).interpret(t"throw new RuntimeException(\"boom\")")

      . assert:
          case Repl.Outcome.Threw(_, _, _) => true
          case _                           => false

      test(m"a thrown exception's reply renders its stack trace"):
        isolated:
          Opened(Repl()).react(0, t"throw new RuntimeException(\"boom\")")

      . assert:
          case threw: Repl.Reply.Threw =>
            val trace: Text = problemsOf(threw)

            trace.contains(t"RuntimeException") && trace.contains(t"boom") &&
              trace.contains(t".scala")

          case _ => false

    suite(m"REPL binding tests"):
      given Scalac[3.9, Toolchain.Universe.Classfile] = Scalac(Nil)

      test(m"captured values and a lifted definition are usable in the REPL"):
        isolated:
          val greeting: String = "hello"
          var counter:  Int    = 5

          val repl = Repl[3.9]:
            val text  = greeting
            val count = counter
            def total: Int = text.length + count

          Opened(repl)

          repl.interpret(t"println(total)")     // "hello".length + 5

      . assert:
          case Repl.Outcome.Ran(_, _, _, _, _) => true
          case _                               => false

      test(m"a lifted import is in scope for REPL lines"):
        isolated:
          // the lifted import is consumed by the macro, so it reads as unused here
          @scala.annotation.nowarn val repl = Repl[3.9]:
            import scala.collection.mutable.ListBuffer

          Opened(repl)

          repl.interpret(t"println(ListBuffer(1, 2, 3).sum)")

      . assert:
          case Repl.Outcome.Ran(_, _, _, _, _) => true
          case _                               => false

      test(m"a captured value persists across several lines"):
        isolated:
          val secret: Int = 42

          val repl = Repl[3.9]:
            val seed = secret

          Opened(repl)

          repl.interpret(t"val doubled = seed*2")
          repl.interpret(t"println(doubled + seed)")

      . assert:
          case Repl.Outcome.Ran(_, _, _, _, _) => true
          case _                               => false

    suite(m"REPL result rendering"):
      given Scalac[3.9, Toolchain.Universe.Classfile] = Scalac(Nil)

      test(m"an expression's value is rendered by its exhibit"):
        isolated:
          Opened(Repl()).interpret(t"21 * 2")

      . assert:
          case Repl.Outcome.Ran(_, value, _, _, _) => shown(value).let(_ == t"42").or(false)
          case _                                   => false

      test(m"a type/class definition renders no value"):
        isolated:
          Opened(Repl()).interpret(t"class C(n: Int)")

      . assert:
          case Repl.Outcome.Ran(_, value, _, _, _) => value.absent
          case _                                   => false

      test(m"a result is bound to a type-derived name, usable on a later line"):
        isolated:
          val repl = Opened(Repl())
          val first = repl.interpret(t"List(1, 2, 3)")
          (first, repl.interpret(t"list.size"))

      . assert:
          case (Repl.Outcome.Ran(_, _, _, name, _), Repl.Outcome.Ran(_, value, _, _, _)) =>
            name == t"list" && shown(value).let(_ == t"3").or(false)

          case _ => false

      test(m"a repeated result type gets a numbered name to avoid a collision"):
        isolated:
          val repl = Opened(Repl())
          repl.interpret(t"List(1)")
          repl.interpret(t"List(2)")

      . assert:
          case Repl.Outcome.Ran(_, _, _, name, _) => name == t"list2"
          case _                                  => false

      test(m"stdout printed while a line runs is captured"):
        isolated:
          Opened(Repl()).interpret(t"println(7)")

      . assert:
          case Repl.Outcome.Ran(_, _, output, _, _) => output.contains(t"7")
          case _                                    => false

      test(m"multi-line code keeps its newlines when tokenized"):
        Repl.tokenize(t"val x = 1\nval y = 2").map(_.text).join

      . assert(_.contains(t"\n"))

    // `classify` decides whether a line is handed to the compiler or (in a front-end) to an
    // assistant. Everything ambiguous defaults to `Code`, so misclassifying code as language is
    // the costly direction: the code corpus therefore leans on typo'd and malformed lines, and on
    // the Soundness infix idioms built from English prepositions. No compiler session is needed —
    // classification uses only the parser.
    suite(m"code/language classification"):
      def misclassified(expected: Repl.Verdict, samples: List[Text]): List[Text] =
        samples.filter: code => Repl.classify(code) != expected

      test(m"well-formed Scala classifies as code"):
        misclassified(Repl.Verdict.Code, List
          ( t"val x = 40 + 2",
            t"var counter = 0",
            t"def double(n: Int): Int = n * 2",
            t"def factorial(n: Int): Int = if n <= 1 then 1 else n * factorial(n - 1)",
            t"List(1, 2, 3).map(_ + 1)",
            t"xs.foldLeft(0)(_ + _)",
            t"println(\"hello world\")",
            t"import scala.collection.mutable.ListBuffer",
            t"case class Point(x: Int, y: Int)",
            t"object Config { val port = 8080 }",
            t"trait Monoid[T] { def empty: T }",
            t"for i <- 1 to 10 yield i * i",
            t"val s = \"the quick brown fox jumps over the lazy dog\"",
            t"List('a', 'b', 'c')",
            t"enum Colour { case Red, Green, Blue }",
            t"given Ordering[Int] = Ordering.Int.reverse",
            t"extension (s: String) def shout: String = s.toUpperCase",
            t"lazy val heavy = compute()",
            t"throw new RuntimeException(\"boom\")",
            t"while x < 10 do x += 1",
            t"count += 1",
            t"x match { case Some(y) => y; case None => 0 }" ))

      . assert(_ == List())

      test(m"Soundness infix idioms classify as code"):
        misclassified(Repl.Verdict.Code, List
          ( t"x is Positive",
            t"2 of 5",
            t"path in directory",
            t"sorted by name",
            t"value or default",
            t"input as Text",
            t"x max y min z" ))

      . assert(_ == List())

      test(m"typo'd or malformed Scala still classifies as code"):
        misclassified(Repl.Verdict.Code, List
          ( t"val x = 5 pritnln(x)",
            t"prinltn(\"hello\")",
            t"List(1, 2, 3).mpa(_ + 1)",
            t"if x then y esle z",
            t"def f(x: Int = x * 2",
            t"val n: Int = \"forty\"",
            t"impotr scala.collection",
            t"List(1, 2, 3) foldLeft 0 (_ + _)" ))

      . assert(_ == List())

      test(m"natural-language input classifies as language"):
        misclassified(Repl.Verdict.Language, List
          ( t"what is the type of x",
            t"how do I reverse a list",
            t"please show me the last result",
            t"why does this fail to compile",
            t"can you explain the previous error",
            t"what does this method do",
            t"how are you",
            t"what went wrong",
            t"show me all the methods on a list",
            t"is there a way to undo the last import",
            t"why is this list empty",
            t"please write a function that reverses a string",
            t"what's the difference between a list and a vector",
            t"how can I make this compile",
            t"don't evaluate this",
            t"what time is it",
            t"explain the last error message",
            t"why is x not defined",
            t"what does the compiler mean by this",
            t"how much memory does this session use" ))

      . assert(_ == List())

      test(m"short or ambiguous input defaults to code"):
        misclassified(Repl.Verdict.Code, List
          ( t"help",
            t"exit",
            t"list",
            t"thanks",
            t"hello",
            t"x",
            t"res1",
            t"why?",
            t"1 + 1",
            t"val x =" ))

      . assert(_ == List())

      test(m"a leading space forces a prose-shaped line to classify as code"):
        Repl.classify(t" what is the type of x")

      . assert(_ == Repl.Verdict.Code)

      test(m"a slash-command line classifies as code"):
        Repl.classify(t"/set experimental")

      . assert(_ == Repl.Verdict.Code)

    // The client derives one `--flag` per setting from `Repl.settings`, so the two cannot drift;
    // the flags the user asked for by name are the ones this list must keep providing.
    suite(m"settings flags"):
      // Asserted as a SUPERSET, so that adding a setting is not a test failure — only LOSING one
      // is. (Written the other way round, this failed the moment `jsr45` was added, which is
      // exactly the change it should have been indifferent to.)
      test(m"the documented settings are all addressable by name"):
        Repl.settings.map(_.name).to[Set]

      . assert: (names: Set[Text]) =>
          List
            ( t"experimental", t"explain", t"explicit-nulls", t"deprecation", t"feature",
              t"new-syntax", t"postfixOps", t"implicitConversions", t"reflectiveCalls", t"dynamics",
              t"existentials", t"strictEquality", t"adhocExtensions", t"unsafeNulls",
              t"captureChecking", t"saferExceptions", t"pureFunctions", t"namedTuples",
              t"modularity", t"betterFors", t"erasedDefinitions", t"genericNumberLiterals" )

          . all: (name: Text) => names.has(name)

      test
        ( m"`experimental` and `feature` are compiler settings, so " +
          m"`--experimental`/`--feature` map to /set" ):

        Repl.settings.filter { s => s.name == t"experimental" || s.name == t"feature" }.map(_.kind)

      . assert(_ == List(Repl.Kind.Set, Repl.Kind.Set))

      test(m"a setting name is always a usable flag name"):
        Repl.settings.map(_.name).filter: name =>
          name == t"" || name.s.exists: char => char.isWhitespace || char == '='

      . assert(_ == List())

      // `-Xjsr45` is what lets `StackTraceRender`'s resolver expand a REPL line's inline chain, and
      // it is a compiler option, so it must be a `/set` (not a `/language`) setting.
      test(m"`jsr45` is a compiler setting"):
        Repl.settings.filter(_.name == t"jsr45").map(_.kind)

      . assert(_ == List(Repl.Kind.Set))

      // `version` and `force` are the standard flags `Flame.standard` (pyrocosm-cli) reads ahead of
      // flame's own, so a setting of either name would be shadowed by them.
      test(m"no setting name collides with an existing flag"):
        Repl.settings.map(_.name).filter: name =>
          Set(t"port", t"host", t"session", t"set", t"language", t"basic", t"version", t"force")
          . has(name)

      . assert(_ == List())

    suite(m"Exhibiting replies"):
      given Scalac[3.9, Toolchain.Universe.Classfile] = Scalac(Nil)

      // Every piece of text in a run of blocks, for checks that do not care about structure.
      def texts(blocks: List[Block]): Text =
        def inline(node: Inline): Text = node match
          case Inline.Textual(text)      => text
          case Inline.Snippet(_, tokens) => tokens.map(_.text).join
          case Inline.Phrase(content)    => content.map(inline).join
          case Inline.Emphasis(content)  => content.map(inline).join
          case Inline.Strong(content)    => content.map(inline).join
          case Inline.Toned(_, content)  => content.map(inline).join
          case Inline.Numeral(value, _)  => value.toString.tt
          case Inline.Swatch(_)          => t"■"
          case _                         => t""

        def block(node: Block): Text = node match
          case Block.Paragraph(content)                         => content.map(inline).join
          case Block.Group(content)                             => texts(content)
          case Block.Notice(_, _, content)                      => texts(content)
          case Block.Diagnostic(_, _, message, excerpt, detail, _) =>
            texts(message + excerpt + detail)
          case Block.Output(text, _, _)                         => text

          case Block.Code(_, lines, _, _, _, _, _, _) =>
            lines.map(_.tokens.map(_.text).join).join(t"\n")

          case Block.Table(_, rows, _) =>
            rows.map(_.cells.map(_.content.map(inline).join).join(t" ")).join(t"\n")

          case Block.Trace(stacks) =>
            def describe(stack: Block.Trace.Stack): Text =
              t"${stack.className}: ${stack.message.map(inline).join}"

            stacks.map(describe).join(t"\n")

          // A missing given's explanation is a tree: each node's label, parents first.
          case Block.Tree(roots) =>
            def labels(node: Block.TreeNode): List[Text] =
              node.label.map(inline).join :: node.children.flatMap(labels)

            roots.flatMap(labels).join(t"\n")

          case _ =>
            t""

        blocks.map(block).join(t"\n")

      // The blocks inside every group of an encoded run of blocks.
      def grouped(blocks: Text): List[Block] =
        Blocks.decode(blocks).sweep { case Block.Group(content) => content }
        . bind: (content: List[Block]) => content

      def exhibiting(using Monitor, System, Probate): Repl[3.9] =
        Opened(Repl.make[3.9](Repl.Prelude.empty, Repl.Rendering.Exhibit(false)))

      test(m"a result is exhibited as blocks, with no text rendering"):
        isolated(exhibiting.react(0, t"val n = 1 + 1"))

      . assert:
          case Repl.Reply.Ran(_, value, _, _, _, diagnostics, _, _, blocks) =>
            val text = texts(Blocks.decode(blocks))
            value.absent && diagnostics == t"" && text.contains(t"n") && text.contains(t"2") &&
              text.contains(t"Int")

          case _ => false

      // A line which fails to type takes its generated render line down with it: the binding has
      // no type, so the exhibit's `Presentable` is ambiguous. Only the user's own error is told.
      test(m"a rejected line reports no error from its generated render line"):
        isolated:
          val repl = exhibiting
          repl.react(0, t"trait Scale { type Result }")
          repl.react(1, t"def scaled(using scale: Scale): scale.Result = ???")
          repl.react(2, t"scaled")

      . assert:
          case Repl.Reply.Rejected(_, _, _, blocks) =>
            blocks.contains(t"Scale") && !blocks.contains(t"Presentable")

          case _ => false

      test(m"a bytecode listing is a table per method, with its names demangled"):
        isolated:
          exhibiting.react
            ( 0, t"/bytecode def fib(n: Int): Int = if n < 2 then n else fib(n - 1) + fib(n - 2)" )

      . assert:
          case Repl.Reply.Ran(_, value, output, _, _, _, _, _, blocks) =>
            val decoded = Blocks.decode(blocks)
            val text = texts(decoded)

            // The listing is a group of groups, one per method, each a header and a table.
            def tables(blocks: List[Block]): List[Block.Table] = blocks.bind:
              case table: Block.Table   => List(table)
              case Block.Group(content) => tables(content)
              case _                    => Nil

            value.absent && output == t"" && !tables(decoded).nil && text.contains(t"fib()") &&
              text.contains(t"invoke·virtual line") && text.contains(t" ⌗ fib()") &&
              !text.contains(t"rs$$line$$") && !text.contains(t"rs#line") &&
              !blocks.contains(t"\u001b")

          case _ => false

      test(m"a TASTy tree is a tree block, free of the wrapper object"):
        isolated(exhibiting.react(0, t"/tasty (x: Int) => x + 1"))

      . assert:
          case Repl.Reply.Ran(_, value, output, _, _, _, _, _, blocks) =>
            def labels(node: Block.TreeNode): Text =
              (Inline.plain(node.label) :: node.children.map(labels)).join(t"\n")

            val trees: List[Block.Tree] = Blocks.decode(blocks).sweep { case tree: Block.Tree => tree }
            val text: Text = trees.bind(_.roots).map(labels).join(t"\n")

            value.absent && output == t"" && !trees.nil && text.contains(t"Int") &&
              !text.contains(t"rs$$line$$") && !text.contains(t"rs#line") &&
              !blocks.contains(t"\u001b")

          case _ => false

      test(m"captured output becomes output blocks by stream"):
        isolated:
          exhibiting.react
            ( 0, t"java.lang.System.out.println(\"hi\"); java.lang.System.err.println(\"oh\")" )

      . assert:
          case Repl.Reply.Ran(_, _, _, _, _, _, _, _, blocks) =>
            Blocks.decode(blocks).sweep { case Block.Output(text, error, _) => (text.trim, error) } ==
              List((t"hi", false), (t"oh", true))

          case _ => false

      test(m"a reply's blocks are told apart: what it printed, and its value without its name"):
        isolated:
          val reply = exhibiting.react(0, t"val n = { println(\"hi\"); 40 + 2 }")
          val parts: Blocks.Parts = Blocks.parts(reply)
          (texts(parts.output), parts.problems.size, valueOf(reply), texts(Blocks.of(reply)))

      . assert: (output, problems, value, whole) =>
          output.contains(t"hi") && problems == 0 && value == t"42" && whole.contains(t"n = ") &&
            whole.contains(t": Int")

      test(m"a rejected line's blocks are all of what is wrong, and it has no value"):
        isolated:
          val reply = exhibiting.react(0, t"val n: Int = \"hello\"")
          val parts: Blocks.Parts = Blocks.parts(reply)
          (parts.output.size, parts.problems.size, parts.value.absent, problemsOf(reply))

      . assert: (output, problems, valueless, text) =>
          output == 0 && problems == 1 && valueless && text.contains(t"Required: Int")

      test(m"a line which evaluates to Unit has what it printed, and no value"):
        isolated:
          val reply = exhibiting.react(0, t"println(\"hi\")")
          (Blocks.parts(reply).output.size, valueOf(reply))

      . assert(_ == (1, Unset))

      test(m"the REST API's answer says a value, and what is wrong, as plain text"):
        isolated:
          val repl = exhibiting
          val ran: ApiResult = apiResult(repl.react(0, t"1 + 1"))
          val rejected: ApiResult = apiResult(repl.react(1, t"val n: Int = \"hello\""))
          val threw: ApiResult = apiResult(repl.react(2, t"sys.error(\"boom\")"))

          ( (ran.status, ran.value, ran.tpe, ran.base, ran.diagnostics),
            (rejected.status, rejected.value, rejected.diagnostics),
            (threw.status, threw.diagnostics.contains(t"RuntimeException: boom")) )

      // The diagnostic has the compiler's bolt code for it, between its severity and its message.
      . assert: (ran, rejected, threw) =>
          ran == (t"ran", t"2", t"2", t"Int", t"") &&
            rejected(0) == t"error" && rejected(1) == t"" &&
            rejected(2).starts(t"error: ↯/p.") &&
            rejected(2).ends(t" Found:    \"hello\" Required: Int") &&
            threw == (t"error", true)

      test(m"a rejection's diagnostics are diagnostics of failure"):
        isolated(exhibiting.react(0, t"val n: Int = \"hello\""))

      . assert:
          case Repl.Reply.Rejected(_, diagnostics, tokens, blocks) =>
            val decoded = Blocks.decode(blocks)

            def failure(block: Block): Boolean = block match
              case Block.Diagnostic(Tone.Failure, _, _, _, _, _) => true
              case _                                          => false

            diagnostics == t"" && decoded.exists(failure) && texts(decoded).contains(t"Int") &&
              tokens.exists(_.mark.present)

          case _ => false

      test(m"a thrown exception is exhibited as a stack trace"):
        isolated(exhibiting.react(0, t"throw new java.lang.RuntimeException(\"boom\")"))

      . assert:
          case Repl.Reply.Threw(_, _, diagnostics, _, _, blocks) =>
            diagnostics == t"" && texts(Blocks.decode(blocks)).contains(t"boom")

          case _ => false

      test(m"a diagnostic with a blank line inside survives the wire"):
        isolated:
          val repl = exhibiting
          repl.react(0, t"/set experimental")
          repl.react(0, t"import soundness.*")
          repl.react(0, t"sleep(3*Second) yet println(\"hello\")")

      . assert:
          case Repl.Reply.Rejected(_, _, _, blocks) =>
            val decoded = Blocks.decode(blocks)
            !decoded.nil && texts(decoded).contains(t"Monitor")

          case _ => false

      test(m"a raster image is exhibited as an image carried in a data: URI"):
        isolated:
          val repl = exhibiting
          repl.react(0, t"/set experimental")
          repl.react(0, t"import soundness.*")
          repl.react(0, t"Raster(2, 2) { (x, y) => Chroma(255, 0, 0) }")

      . assert:
          case Repl.Reply.Ran(_, _, _, _, _, _, _, _, blocks) =>
            grouped(blocks).exists:
              case Block.Image(source, alt) =>
                source.starts(t"data:image/png;base64,") && alt == t"2×2 PNG"

              case _ =>
                false

          case _ => false

      test(m"a raster image in a format is exhibited in that format"):
        isolated:
          val repl = exhibiting
          repl.react(0, t"/set experimental")
          repl.react(0, t"import soundness.*")
          repl.react(0, t"Raster(2, 2) { (x, y) => Chroma(255, 0, 0) }.to[Gif]")

      . assert:
          case Repl.Reply.Ran(_, _, _, _, _, _, _, _, blocks) =>
            grouped(blocks).exists:
              case Block.Image(source, alt) =>
                source.starts(t"data:image/gif;base64,") && alt == t"2×2 GIF"

              case _ =>
                false

          case _ => false

      test(m"a colour is exhibited as its swatch and its hexadecimal"):
        isolated:
          val repl = exhibiting
          repl.react(0, t"/set experimental")
          repl.react(0, t"import soundness.*")
          repl.react(0, t"WebColors.Red")

      . assert:
          case Repl.Reply.Ran(_, _, _, _, _, _, _, _, blocks) =>
            texts(Blocks.decode(blocks)).contains(t"■ #ff0000")

          case _ => false

      test(m"a daub mixed of two colours is exhibited as the swatch of what it has come to"):
        isolated:
          val repl = exhibiting
          repl.react(0, t"/set experimental")
          repl.react(0, t"import soundness.*, mixing.proportionalMixing")
          repl.react(0, t"5*WebColors.Red + 3*WebColors.Yellow")

      . assert:
          case Repl.Reply.Ran(_, _, _, _, _, _, _, _, blocks) =>
            texts(Blocks.decode(blocks)).contains(t"■ #ff5f00")

          case _ => false

      test(m"an SVG drawing is exhibited as a figure carrying its markup"):
        isolated:
          val repl = exhibiting
          repl.react(0, t"/set experimental")
          repl.react(0, t"import soundness.*")
          repl.react(0, t"Svg(10, 5)")

      . assert:
          case Repl.Reply.Ran(_, _, _, _, _, _, _, _, blocks) =>
            grouped(blocks).exists:
              case Block.Figure(figure) => figure.svg.starts(t"<svg")
              case _                    => false

          case _ => false

      test(m"a connection answers a submission and pushes an asynchronous one"):
        isolated:
          val sessions = Sessions(Repl.Rendering.Exhibit(true))
          val lock = Mutex()
          var sent: List[Repl.Reply] = Nil
          val connection = sessions.connection: reply => lock { sent = reply :: sent }
          val first = connection.respond(Repl.Request.Submit(1, t"1 + 1"))
          connection.respond(Repl.Request.Submit(2, t"/set async"))
          val third = connection.respond(Repl.Request.Submit(3, t"6 * 7"))

          // The asynchronous submission answers on another strand, so the replies are awaited
          // rather than assumed: two of them, or a generous deadline, whichever comes first.
          var waited: Int = 0

          while lock(sent.size) < 2 && waited < 20000 do
            snooze(50*Milli(Second))
            waited += 50

          (first, third, lock(sent.reverse))

      . assert:
          case (Repl.Reply.Ran(1, _, _, _, _, _, _, _, _), Unset, replies) =>
            replies.exists { case Repl.Reply.Pending(3) => true; case _ => false } &&
              replies.exists:
                case Repl.Reply.Ran(3, _, _, _, _, _, _, _, blocks) =>
                  texts(Blocks.decode(blocks)).contains(t"42")

                case _ =>
                  false

          case _ => false

    suite(m"REPL interface"):
      // An engine whose replies the test supplies, recording every request it is given.
      class FakeEngine extends Engine:
        // Recorded newest-first and reversed when read, so appending is a cons.
        var recorded: List[Repl.Request] = Nil
        val callbacks: Registry.Shared[Int, Repl.Reply -> Unit] = Registry.Shared()
        var sink: Repl.Reply -> Unit = _ => ()
        var next: Int = 0
        var closed: Boolean = false

        def requests: List[Repl.Request] = recorded.reverse

        def request(request: Int => Repl.Request)(reply: Repl.Reply => Unit): Unit =
          next += 1
          recorded = request(next) :: recorded
          val callback: Repl.Reply -> Unit = scala.caps.unsafe.unsafeAssumePure(reply)
          val id: Int = next
          callbacks(_.put(id, callback))

        def send(request: Int => Repl.Request): Unit =
          next += 1
          recorded = request(next) :: recorded

        def pushed(sink: Repl.Reply => Unit): Unit =
          this.sink = scala.caps.unsafe.unsafeAssumePure(sink)

        def close(): Unit = closed = true
        def answer(id: Int, reply: Repl.Reply): Unit =
          callbacks(_.probe(id, Unset)).let(_(reply))
        def push(reply: Repl.Reply): Unit = sink(reply)

        def submissions: List[Repl.Request.Submit] =
          requests.sweep { case submit: Repl.Request.Submit => submit }

      def blocksOf(text: Text): Text = Blocks.encode(List(Block.paragraph(text)))

      def pendingEntry(block: Block): Boolean = block match
        case Block.Group(content) =>
          content.last.lay(false) { case Block.Gauge(_, _) => true; case _ => false }

        case _ =>
          false

      def texts(blocks: List[Block]): Text =
        def inline(node: Inline): Text = node match
          case Inline.Textual(text)      => text
          case Inline.Snippet(_, tokens) => tokens.map(_.text).join
          case Inline.Phrase(content)    => content.map(inline).join
          case Inline.Emphasis(content)  => content.map(inline).join
          case Inline.Toned(_, content)  => content.map(inline).join
          case Inline.Numeral(value, _)  => value.toString.tt
          case _                         => t""

        def block(node: Block): Text = node match
          case Block.Paragraph(content)                         => content.map(inline).join
          case Block.Group(content)                             => texts(content)
          case Block.Notice(_, _, content)                      => texts(content)
          case Block.Diagnostic(_, _, message, excerpt, detail, _) =>
            texts(message + excerpt + detail)
          case Block.Output(text, _, _)                         => text

          case Block.Trace(stacks) =>
            def describe(stack: Block.Trace.Stack): Text =
              t"${stack.className}: ${stack.message.map(inline).join}"

            stacks.map(describe).join(t"\n")

          case _ =>
            t""

        blocks.map(block).join(t"\n")

      def fresh(options: ReplInterface.Options = ReplInterface.Options())(using Monitor, Probate)
      :   (FakeEngine, ReplInterface) =

        val engine = FakeEngine()
        (engine, scala.caps.unsafe.unsafeAssumePure(ReplInterface(engine, options)))

      test(m"a submission becomes a pending entry and a request"):
        isolated:
          val (engine, interface) = fresh()
          interface.handle(Event.Submitted(interface.field.input, t"1 + 1"))
          (engine.submissions, interface.transcript())

      . assert: (submissions, entries) =>
          submissions.head.lay(false)(_.code == t"1 + 1") && submissions.size == 1 &&
            entries.size == 1 && entries.head.lay(false)(pendingEntry)

      test(m"Flame has words in thirteen languages, a region's as its language's, else English"):
        def said(tongue: Optional[Text]): Text =
          given Locale[pyrocosm.Tongue.Chrome] =
            pyrocosm.Tongue.locale(tongue.lay(Nil: List[Text])(List(_)))

          Phrases.sessions()

        ( pyrocosm.Tongue.chrome.stdlib.size, said(t"de-AT"), said(t"ja"), said(t"ko"), said(t"nl"),
          said(Unset) )

      . assert(_ == (13, t"Sitzungen", t"セッション", t"세션", t"Sessions", t"Sessions"))

      test(m"a reader is given the first of their languages Flame has words for"):
        def said(languages: List[Text]): Text =
          given Locale[pyrocosm.Tongue.Chrome] = pyrocosm.Audience(languages).locale()
          Phrases.warmingUp()

        (said(List(t"nl", t"pt-BR", t"fr")), said(List(t"nl")), said(Nil))

      . assert(_ == (t"aquecendo", t"warming up", t"warming up"))

      test(m"a page's own words are in its reader's language, and a terminal's in English"):
        isolated:
          def shown(options: ReplInterface.Options): (Text, Text) =
            val (engine, interface) = fresh(options.copy(navigation = true, quitAllowed = false))
            interface.handle(Event.Submitted(interface.field.input, t"/quit"))

            val title: Text = interface.interface.panels.head.let(_.title).let(Inline.plain(_)).or(t"")

            (title, texts(interface.transcript().to[List]))

          val japanese: Locale[pyrocosm.Tongue.Chrome] = pyrocosm.Tongue.locale(List(t"ja"))
          (shown(ReplInterface.Options(locale = japanese)), shown(ReplInterface.Options()))

      . assert: (japanese, english) =>
          japanese(0) == t"セッション" && japanese(1).contains(t"サーバーを停止することはできません") &&
            english(0) == t"Sessions" && english(1).contains(t"A page cannot stop the server")

      test(m"a session which cannot be joined fails with its bolt code"):
        isolated:
          val join = ReplInterface.Session.Join(t"work")
          val (engine, interface) = fresh(ReplInterface.Options(session = join))
          interface.start()
          engine.answer(1, Repl.Reply.Session(1, t"work", Nil, Repl.SessionOutcome.Missing))
          (interface.failure, texts(interface.transcript().to[List]))

      . assert: (failure, shown) =>
          failure == t"↯/f.17.2.1 No session named 'work'" && shown.contains(failure.or(t"-"))

      // The reply names the session the connection is on, which is none: the name refused is the
      // one which was asked for.
      test(m"a name which is taken on the machine is said to be, with its bolt code"):
        isolated:
          val create = ReplInterface.Session.Create(t"work")
          val (engine, interface) = fresh(ReplInterface.Options(session = create))
          interface.start()
          engine.answer(1, Repl.Reply.Session(1, t"", Nil, Repl.SessionOutcome.Taken))
          interface.failure

      . assert(_ == t"↯/f.17.2.3 The name 'work' is taken on this machine")

      test(m"a failed reply is shown after its bolt code's label"):
        isolated:
          val (engine, interface) = fresh()
          interface.handle(Event.Submitted(interface.field.input, t"1 + 1"))
          val id = engine.submissions.head.let(_.id).or(0)
          val bolt = FlameBolts(FlameBolts.core, 1, 1)
          engine.answer(id, Repl.failed(id, bolt, t"the input could not be processed"))
          texts(interface.transcript().to[List])

      . assert(_.contains(t"↯/f.17.1.1 the input could not be processed"))

      test(m"a failure carries the code of the error it is reported on account of"):
        import errorDiagnostics.emptyDiagnostics
        val tel: Tel.Error = Tel.Error(Tel.Error.Reason.TooManyAtoms)
        val bolt = FlameBolts(FlameBolts.core, 1, 4)

        ( bolt.carrying(FlameBolts.of(tel)).text,
          bolt.carrying(FlameBolts.of(RuntimeException("unexpected"))).text,
          tel.bolt.text )

      . assert: (carried, plain, cause) =>
          carried == t"↯/f.17.1.4${cause.skip(1)}" && plain == t"↯/f.17.1.4" && cause != t""

      test(m"the server's warm-up shows as a gauge above the prompt until it is over"):
        isolated:
          val (engine, interface) = fresh()
          engine.push(Repl.Reply.Warming(0, 30, 100))
          val during = interface.status()
          engine.push(Repl.Reply.Warming(0, 100, 100))
          (during, interface.status(), interface.transcript())

      . assert:
          case (Sequence(Block.Gauge(_, _)), Sequence(), Sequence()) => true
          case _                                                     => false

      test(m"a rejection with advice to come stays pending until the advice settles it"):
        isolated:
          val (engine, interface) = fresh()
          interface.handle(Event.Submitted(interface.field.input, t"summon[Missing]"))
          engine.push(Repl.Reply.Advising(1))
          engine.answer(1, Repl.Reply.Rejected(1, t"", Nil, blocksOf(t"no given")))
          val during = interface.transcript()
          engine.push(Repl.Reply.Advised(1, t"", Nil, blocksOf(t"try this given")))
          (during, interface.transcript())

      . assert: (during, after) =>
          during.head.lay(false)(pendingEntry) && texts(during.to[List]).contains(t"no given") &&
            !after.head.lay(true)(pendingEntry) &&
            texts(after.to[List]).contains(t"try this given") &&
            !texts(after.to[List]).contains(t"no given")

      test(m"a Diagnosing push captions the pending entry's gauge until the reply settles it"):
        isolated:
          val (engine, interface) = fresh()
          interface.handle(Event.Submitted(interface.field.input, t"undefinedName"))
          val before = interface.transcript()
          engine.push(Repl.Reply.Diagnosing(1))
          val during = interface.transcript()
          engine.answer(1, Repl.Reply.Rejected(1, t"", Nil, blocksOf(t"not found")))
          (before, during, interface.transcript())

      . assert: (before, during, after) =>
          def caption(blocks: Sequence[Block]): Text = blocks.head.lay(t""):
            case Block.Group(content) =>
              content.last.lay(t""):
                case Block.Gauge(_, caption) => texts(List(Block.Paragraph(caption.or(Nil))))
                case _                       => t""

            case _ =>
              t""

          caption(before) == t"evaluating" && caption(during) == t"diagnosing" &&
            pendingEntry(during.head.or(Block.Group(Nil))) &&
            !after.head.lay(true)(pendingEntry) && texts(after.to[List]).contains(t"not found")

      test(m"a trailing blank line is stripped from a submission"):
        isolated:
          val (engine, interface) = fresh()
          interface.handle(Event.Submitted(interface.field.input, t"val x = 1\n  x\n"))
          engine.submissions.map(_.code)

      . assert(_ == List(t"val x = 1\n  x"))

      test(m"an engine answering before the request returns still settles the entry"):
        isolated:
          val engine = FakeEngine()

          val interface: ReplInterface =
            scala.caps.unsafe.unsafeAssumePure(ReplInterface(engine, ReplInterface.Options()))

          val immediate: Engine = new Engine:
            def request(request: Int => Repl.Request)(reply: Repl.Reply => Unit): Unit =
              request(7) match
                case Repl.Request.Submit(id, _) =>
                  val blocks = blocksOf(t"at once")
                  reply(Repl.Reply.Ran(id, Unset, t"", Unset, Unset, t"", Nil, Nil, blocks))

                case _ =>
                  ()

            def send(request: Int => Repl.Request): Unit = ()
            def pushed(sink: Repl.Reply => Unit): Unit = ()
            def close(): Unit = ()

          val prompt: ReplInterface =
            scala.caps.unsafe.unsafeAssumePure(ReplInterface(immediate, ReplInterface.Options()))

          prompt.handle(Event.Submitted(prompt.field.input, t"1 + 1"))
          prompt.transcript()

      . assert: entries =>
          entries.size == 1 && !entries.head.lay(false)(pendingEntry) &&
            texts(entries.to[List]).contains(t"at once")

      test(m"the reply settles the entry in place"):
        isolated:
          val (engine, interface) = fresh()
          interface.handle(Event.Submitted(interface.field.input, t"1 + 1"))
          val id = engine.submissions.head.let(_.id).or(0)
          val blocks = blocksOf(t"res0: Int = 2")
          engine.answer(id, Repl.Reply.Ran(id, Unset, t"", Unset, Unset, t"", Nil, Nil, blocks))
          interface.transcript()

      . assert: entries =>
          entries.size == 1 && !entries.head.lay(false)(pendingEntry) &&
            texts(entries.to[List]).contains(t"res0: Int = 2")

      test(m"an asynchronous run streams its output before its reply fills the entry"):
        isolated:
          val (engine, interface) = fresh()
          interface.handle(Event.Submitted(interface.field.input, t"slow()"))
          val id = engine.submissions.head.let(_.id).or(0)
          engine.answer(id, Repl.Reply.Pending(id))
          engine.push(Repl.Reply.Output(id, t"hi\n", Repl.stdoutStream))
          val streaming = interface.transcript()
          val spans = List(Repl.OutputSpan(Repl.stdoutStream, 0, 3))
          engine.push(Repl.Reply.Ran(id, Unset, t"hi\n", Unset, Unset, t"", Nil, spans, t""))
          (streaming, interface.transcript())

      . assert:
          case (streaming, settled) =>
            // The streamed chunk shows while the run is pending; the reply then carries the whole
            // output itself, shown once.
            streaming.head.lay(false)(pendingEntry) && texts(streaming.to[List]).contains(t"hi") &&
              !settled.head.lay(false)(pendingEntry) && texts(settled.to[List]).cut(t"hi").size == 2

      // What a line printed directly follows its code, inside the entry's frame: that adjacency
      // is what has the web draw the output as the lower part of the code's block. The result
      // is not the code's output, and follows the frame.
      def shape(entries: Sequence[Block]): Text =
        val kinds: List[Text] = entries.head.lay(Nil: List[Text]):
          case Block.Group(content) =>
            content.map:
              case Block.Rule(_)         => t"rule"
              case _: Block.Code         => t"code"
              case Block.Output(_, _, _) => t"output"
              case Block.Gauge(_, _)     => t"gauge"
              case _                     => t"other"

          case _ =>
            Nil

        kinds.join(t" ")

      test(m"a line's output directly follows its code, while it runs and once it has settled"):
        isolated:
          val (engine, interface) = fresh()
          interface.handle(Event.Submitted(interface.field.input, t"slow()"))
          val id = engine.submissions.head.let(_.id).or(0)
          engine.answer(id, Repl.Reply.Pending(id))
          engine.push(Repl.Reply.Output(id, t"hi\n", Repl.stdoutStream))
          engine.push(Repl.Reply.Output(id, t"oops\n", Repl.stderrStream))
          val streaming = shape(interface.transcript())
          val output = List(Block.Output(t"hi\n"), Block.Output(t"oops\n", error = true))
          val blocks = Blocks.encode(output + List(Block.paragraph(t"res0: Int = 2")))
          engine.push(Repl.Reply.Ran(id, Unset, t"", Unset, Unset, t"", Nil, Nil, blocks))
          (streaming, shape(interface.transcript()))

      . assert: (streaming, settled) =>
          streaming == t"rule code output output rule gauge" &&
            settled == t"rule code output output rule other"

      test(m"the chunks a line prints are shown in the order they arrived"):
        isolated:
          val (engine, interface) = fresh()
          interface.handle(Event.Submitted(interface.field.input, t"slow()"))
          val id = engine.submissions.head.let(_.id).or(0)
          engine.answer(id, Repl.Reply.Pending(id))
          engine.push(Repl.Reply.Output(id, t"one\n", Repl.stdoutStream))
          engine.push(Repl.Reply.Output(id, t"two\n", Repl.stderrStream))
          engine.push(Repl.Reply.Output(id, t"three\n", Repl.stdoutStream))

          interface.transcript().head.lay(Nil: List[(Text, Boolean)]):
            case Block.Group(content) =>
              content.sweep { case Block.Output(text, error, _) => (text, error) }

            case _ =>
              Nil

      . assert(_ == List((t"one\n", false), (t"two\n", true), (t"three\n", false)))

      test(m"editing decorates the prompt at once and asks the engine for the scope"):
        isolated:
          val (engine, interface) = fresh()
          interface.handle(Event.Edited(interface.field.input, t"val x = (", 9))
          (engine.requests, interface.field.decoration())

      . assert: (requests, decoration) =>
          def tokenized(request: Repl.Request): Boolean = request match
            case Repl.Request.Tokenize(_, t"val x = (") => true
            case _                                      => false

          requests.size == 1 && requests.head.lay(false)(tokenized) && decoration.incomplete &&
            decoration.tokens.exists(_.text == t"val")

      // Whether the prompt marker is shown in the tone.
      def toned(prompt: List[Inline], tone: Tone): Boolean =
        prompt.exists { case Inline.Toned(`tone`, _) => true; case _ => false }

      test(m"a settled entry echoes its line past the prompt marker's width"):
        isolated:
          val (engine, interface) = fresh()
          interface.handle(Event.Submitted(interface.field.input, t"1 + 1"))
          val id = engine.submissions.head.let(_.id).or(0)
          val blocks = blocksOf(t"res0: Int = 2")
          engine.answer(id, Repl.Reply.Ran(id, Unset, t"", Unset, Unset, t"", Nil, Nil, blocks))
          interface.transcript()

      . assert: entries =>
          def indented(block: Block): Boolean = block match
            case Block.Code(_, lines, _, _, _, _, _, _) =>
              lines.head.lay(false)(_.tokens.head.lay(false)(_.text == t"  "))

            case _ =>
              false

          entries.exists { case Block.Group(content) => content.exists(indented); case _ => false }

      test(m"an import's confirmation is a notice of the clause"):
        isolated:
          val (engine, interface) = fresh()
          val input = t"import scala.collection.mutable.*"
          interface.handle(Event.Submitted(interface.field.input, input))
          val id = engine.submissions.head.let(_.id).or(0)
          val output = Repl.messages.imported(t"scala.collection.mutable.*")
          engine.answer(id, Repl.Reply.Ran(id, Unset, t"$output\n", Unset, Unset, t"", Nil, Nil))
          interface.transcript()

      . assert: entries =>
          val notices: List[Block] = entries.to[List].bind:
            case Block.Group(content) =>
              content.filter { case Block.Notice(Tone.Muted, _, _) => true; case _ => false }

            case _ =>
              Nil

          notices.size == 1 && texts(notices) == t"imported scala.collection.mutable.*"

      test(m"the prompt marker takes the accent tone while the line reads as Scala"):
        isolated:
          val (engine, interface) = fresh()
          val initial = interface.field.decoration().prompt
          interface.handle(Event.Edited(interface.field.input, t"val x = 1", 9))
          (initial, interface.field.decoration().prompt)

      . assert: (initial, edited) => initial == edited && toned(initial, Tone.Accent)

      test(m"the prompt marker takes the info tone once the line reads as natural language"):
        isolated:
          val (engine, interface) = fresh()
          interface.handle(Event.Edited(interface.field.input, t"what is the type of x", 21))
          interface.field.decoration().prompt

      . assert(toned(_, Tone.Info))

      test(m"a submission clears the decoration but keeps the prompt marker"):
        isolated:
          val (engine, interface) = fresh()
          interface.handle(Event.Edited(interface.field.input, t"what is the type of x", 21))
          interface.handle(Event.Edited(interface.field.input, t"", 0))
          interface.handle(Event.Submitted(interface.field.input, t"what is the type of x"))
          interface.field.decoration()

      . assert: decoration =>
          decoration.tokens.nil && decoration.detail.nil && toned(decoration.prompt, Tone.Accent)

      test(m"a multi-line entry submits only after a blank line"):
        isolated:
          val (engine, interface) = fresh()
          interface.handle(Event.Edited(interface.field.input, t"val x = 1\nx", 11))
          val open = interface.field.decoration().incomplete
          interface.handle(Event.Edited(interface.field.input, t"val x = 1\nx\n", 12))
          (open, interface.field.decoration().incomplete)

      . assert(_ == (true, false))

      test(m"a command is never incomplete"):
        isolated:
          val (engine, interface) = fresh()
          interface.handle(Event.Edited(interface.field.input, t"/set async", 10))
          interface.field.decoration()

      . assert: decoration =>
          !decoration.incomplete &&
            decoration.tokens.head.lay(false)(_.accent == Token.Accent.Command)

      def scope(id: Int): Repl.Reply =
        Repl.Reply.Tokenized(id, Nil, true, false, List(Repl.ScopeBinding(t"x", t"Int", false)))

      test(m"a decoration says which version of the text it describes"):
        isolated:
          val (engine, interface) = fresh()
          interface.handle(Event.Edited(interface.field.input, t"val x", 5, 3))
          interface.field.decoration().version

      . assert(_ == 3)

      test(m"a scope computed for an older version of the text is dropped, a current one shown"):
        isolated:
          val (engine, interface) = fresh()
          interface.handle(Event.Edited(interface.field.input, t"xs.map { x =>", 13, 1))
          interface.handle(Event.Edited(interface.field.input, t"xs.map { x =>\n", 14, 2))
          engine.answer(1, scope(1))
          val stale = interface.field.decoration().detail
          engine.answer(2, scope(2))
          (stale.nil, interface.field.decoration().detail.nil)

      . assert(_ == (true, false))

      test(m"a lone completion is proposed as a revision of the version it was asked for"):
        isolated:
          val (engine, interface) = fresh()
          interface.field.value() = t"1.toLo"
          interface.handle(Event.Edited(interface.field.input, t"1.toLo", 6, 4))
          interface.handle(Event.Key(Keypress.Tab))
          val id = engine.requests.size
          val item = Repl.CompletionItem(t"toLong", t"method", t"Long")
          engine.answer(id, Repl.Reply.Completed(id, List(item)))
          (interface.field.value(), interface.field.revision())

      . assert(_ == (t"1.toLo", Control.Field.Revision(4, t"1.toLong", 8)))

      test(m"a candidate with a qualified name is shown with the info the lookup has for it"):
        isolated:
          val help: List[Text] -> Map[Text, Text] =
            _ => Map(t"scala.Int#toLong" -> t"this number, widened")

          val (engine, interface) = fresh(ReplInterface.Options(help = help))
          interface.field.value() = t"1.to"
          interface.handle(Event.Edited(interface.field.input, t"1.to", 4, 4))
          interface.handle(Event.Key(Keypress.Tab))
          val id = engine.requests.size

          val items =
            List
              ( Repl.CompletionItem(t"toLong", t"method", t"Long", t"scala.Int#toLong"),
                Repl.CompletionItem(t"toLower", t"method", t"String", t"scala.Int#toLower"),
                Repl.CompletionItem(t"/tasty", t"command", t"show the TASTy") )

          engine.answer(id, Repl.Reply.Completed(id, items))
          interface.field.decoration().completions.map(_.info)

      . assert(_ == List(t"this number, widened", Unset, Unset))

      test(m"a candidate has no info without a lookup"):
        isolated:
          val (engine, interface) = fresh()
          interface.field.value() = t"1.to"
          interface.handle(Event.Edited(interface.field.input, t"1.to", 4, 4))
          interface.handle(Event.Key(Keypress.Tab))
          val id = engine.requests.size

          val items =
            List
              ( Repl.CompletionItem(t"toLong", t"method", t"Long", t"scala.Int#toLong"),
                Repl.CompletionItem(t"toLower", t"method", t"String", t"scala.Int#toLower") )

          engine.answer(id, Repl.Reply.Completed(id, items))
          interface.field.decoration().completions.map(_.info)

      . assert(_ == List(Unset, Unset))

      // Fuel's index, as Fuel publishes it: a share whose entries are keyed by their address.
      // `FuelHelp` knows only the keywords, so this is the test's own declaration of them.
      test(m"a candidate is shown with the info Fuel has published for its qualified name"):
        isolated:
          pyrocosm.Filing.temporary: directory =>
            val file: Path on Linux = directory / "share" / "help.ratel"

            val index: FuelIndex =
              FuelIndex(List(FuelEntry(t"scala.Int#toLong", t"this number, widened")))

            Shares.publish(file, index)
            val reader: Shares.Reader = Shares.Reader(file, 0L)

            try
              val help: List[Text] -> Map[Text, Text] = FuelHelp.infos(reader, _)
              val (engine, interface) = fresh(ReplInterface.Options(help = help))
              interface.field.value() = t"1.to"
              interface.handle(Event.Edited(interface.field.input, t"1.to", 4, 4))
              interface.handle(Event.Key(Keypress.Tab))
              val id = engine.requests.size

              val items =
                List
                  ( Repl.CompletionItem(t"toLong", t"method", t"Long", t"scala.Int#toLong"),
                    Repl.CompletionItem(t"toLower", t"method", t"String", t"scala.Int#toLower") )

              engine.answer(id, Repl.Reply.Completed(id, items))
              interface.field.decoration().completions.map(_.info)
            finally reader.close()

      . assert(_ == List(t"this number, widened", Unset))

      test(m"what Fuel publishes next is what the next lookup finds"):
        pyrocosm.Filing.temporary: directory =>
          val file: Path on Linux = directory / "share" / "help.ratel"
          val reader: Shares.Reader = Shares.Reader(file, 0L)

          try
            val unpublished: Optional[Text] = FuelHelp.info(reader, t"scala.Int#toLong")
            Shares.publish(file, FuelIndex(List(FuelEntry(t"scala.Int#toLong", t"widened"))))
            val first: Optional[Text] = FuelHelp.info(reader, t"scala.Int#toLong")

            Shares.publish
              ( file,
                FuelIndex
                  ( List
                      ( FuelEntry(t"scala.Int#toLong", t"this number, as a Long"),
                        FuelEntry(t"scala.Int#toByte", t"this number, as a Byte") ) ) )

            ( unpublished, first, FuelHelp.info(reader, t"scala.Int#toLong"),
              FuelHelp.info(reader, t"scala.Int#toByte"), FuelHelp.info(reader, t"scala.Int#abs") )
          finally reader.close()

      . assert:
          _ == (Unset, t"widened", t"this number, as a Long", t"this number, as a Byte", Unset)

      test(m"a directory's index is that of Fuel's project above it, and nothing without one"):
        pyrocosm.Filing.temporary: directory =>
          val root: Text = directory.encode
          pyrocosm.Filing.replace(directory / ".pyrocosm" / "fuel" / "config.tel", t"")
          pyrocosm.Filing.replace(directory / "src" / "x.scala", t"")

          ( FuelHelp.file(t"$root/src").let(_.encode) == FuelHelp.file(root).let(_.encode),
            FuelHelp.file(root).let(_.encode.ends(t"/share/help.ratel")),
            FuelHelp.of(t"$root/src")(List(t"scala.Int#toLong")).nil )

      . assert(_ == (true, true, true))

      // ── Links to documentation ──────────────────────────────────────────────────────────
      def hinted(tokens: List[Token]): List[(Text, Optional[Text])] =
        tokens.map { (token: Token) => (token.text, token.hint) }

      test(m"a rendered type's names are tokens of their own, but not within a string"):
        val names = Map(t"Xml" -> t"xylophone.Xml", t"List" -> t"scala.collection.immutable.List")
        hinted(Blocks.named(t"List[Xml of \"Xml\"]", names))

      . assert:
          _ == List
            ( (t"List", t"scala.collection.immutable.List"), (t"[", Unset),
              (t"Xml", t"xylophone.Xml"), (t" of \"Xml\"]", Unset) )

      test(m"a token of code names what its type is, where its type is what it names"):
        ( Blocks.address(t"List", t"scala.collection.immutable.List[scala.Int]"),
          Blocks.address(t"Xml", t"xylophone.Xml.type"),
          Blocks.address(t"Text", t"gossamer.Textual#Text"),
          Blocks.address(t"x", t"scala.Int"),
          Blocks.address(t"f", t"scala.Int => scala.Int") )

      . assert:
          _ == (t"scala.collection.immutable.List", t"xylophone.Xml", t"gossamer.Textual#Text",
              Unset, Unset)

      test(m"a result's type knows the address of each name in it"):
        isolated:
          given Scalac[3.9, Toolchain.Universe.Classfile] = Scalac(Nil)
          val repl = Opened(Repl())

          val shown: Optional[Repl.TypeText] = repl.interpret(t"scala.List(scala.Option(1))") match
            case Repl.Outcome.Ran(_, _, _, _, tpe) => tpe
            case _                                 => Unset

          shown.or(Repl.TypeText(t"")) match
            case named: Repl.NamedTypeText =>
              (named.text, named.names.at(t"List"), named.names.at(t"Option"))

            case other =>
              (other.text, Unset, Unset)

      . assert(_ == (t"List[Option[Int]]", t"scala.collection.immutable.List", t"scala.Option"))

      def linkOf(blocks: List[Block]): List[(Text, Optional[Text])] = blocks.flatMap:
        case Block.Group(content) => linkOf(content)

        case Block.Paragraph(content) =>
          content.flatMap:
            case Inline.Snippet(_, tokens) =>
              tokens.map: (token: Token) =>
                val url: Optional[Text] = token.link.let:
                  case Inline.Destination.External(url) => url
                  case _                                => Unset

                (token.text, url)

            case _ =>
              Nil

        case _ =>
          Nil

      val typed: Block =
        Block.Paragraph
          ( List
              ( Inline.Snippet
                  ( pyrocosm.Language.Scala,
                    List
                      ( Token(t"Xml", Token.Accent.Typal, hint = t"xylophone.Xml"),
                        Token(t"Foo", Token.Accent.Typal, hint = t"line.Foo"),
                        Token(t"]", Token.Accent.Typal) ) ) ) )

      test(m"a hinted name with a page links to it, and one without keeps its hint alone"):
        val pages: List[Text] -> Map[Text, Text] = (addresses: List[Text]) =>
          if addresses == List(t"xylophone.Xml", t"line.Foo")
          then Map(t"xylophone.Xml" -> t"http://localhost:8090/fuel/api/xylophone.Xml")
          else Map()

        ( linkOf(Links.resolve(List(typed), pages)),
          Links.resolve(List(typed), _ => Map()) == List(typed) )

      . assert:
          _ == (List
              ( (t"Xml", t"http://localhost:8090/fuel/api/xylophone.Xml"), (t"Foo", Unset),
                (t"]", Unset) ), true)

      test(m"a settled entry's names link to the pages the front-end knows of"):
        isolated:
          val pages: List[Text] -> Map[Text, Text] =
            _ => Map(t"xylophone.Xml" -> t"http://localhost:8090/fuel/api/xylophone.Xml")

          val (engine, interface) = fresh(ReplInterface.Options(pages = pages))
          interface.handle(Event.Submitted(interface.field.input, t"xml"))
          val id = engine.submissions.head.let(_.id).or(0)
          val blocks = Blocks.encode(List(typed))
          engine.answer(id, Repl.Reply.Ran(id, Unset, t"", Unset, Unset, t"", Nil, Nil, blocks))
          linkOf(interface.transcript().to[List]).filter(_(1).present)

      . assert(_ == List((t"Xml", t"http://localhost:8090/fuel/api/xylophone.Xml")))

      test(m"Fuel's pages are found only while a living process says where they are served"):
        pyrocosm.Filing.temporary: directory =>
          val index: Path on Linux = directory / "share" / "pages.ratel"
          val site: Path on Linux = directory / "share" / "site.ratel"
          val pages = FuelPages(List(FuelPage(t"xylophone.Xml", t"/api/xylophone.Xml")))
          Shares.publish(index, pages)
          val reader: Shares.Reader = Shares.Reader(index, 0L)
          val announced: Shares.Reader = Shares.Reader(site, 0L)
          val own: Text = ProcessHandle.current().nn.pid().toString.tt

          try
            val unannounced: Optional[Text] = FuelHelp.root(site, announced)
            Shares.publish(site, FuelSite(t"http://localhost:8090/fuel", own))
            val serving: Optional[Text] = FuelHelp.root(site, announced)
            Shares.publish(site, FuelSite(t"http://localhost:8090/fuel", t"2147483646"))
            val dead: Optional[Text] = FuelHelp.root(site, announced)
            Shares.publish(site, FuelSite(t"http://localhost:8090/fuel", own))
            val again: Optional[Text] = FuelHelp.root(site, announced)
            java.nio.file.Files.delete(java.nio.file.Path.of(site.encode.s))

            ( unannounced, serving, dead, again, FuelHelp.root(site, announced),
              FuelHelp.urls(reader, List(t"xylophone.Xml", t"xylophone.Missing")) )
          finally
            reader.close()
            announced.close()

      . assert:
          _ == (Unset, t"http://localhost:8090/fuel", Unset, t"http://localhost:8090/fuel", Unset,
              Map(t"xylophone.Xml" -> t"/api/xylophone.Xml"))

      test(m"a completion for an older version of the text is dropped"):
        isolated:
          val (engine, interface) = fresh()
          interface.field.value() = t"1.toLo"
          interface.handle(Event.Edited(interface.field.input, t"1.toLo", 6, 4))
          interface.handle(Event.Key(Keypress.Tab))
          val id = engine.requests.size
          interface.handle(Event.Edited(interface.field.input, t"1.toLon", 7, 5))
          val item = Repl.CompletionItem(t"toLong", t"method", t"Long")
          engine.answer(id, Repl.Reply.Completed(id, List(item)))
          (interface.field.revision(), interface.field.decoration().completions.nil)

      . assert(_ == (Unset, true))

      test(m"the clearing on submit overtakes a completion still in flight"):
        isolated:
          val (engine, interface) = fresh()
          interface.field.value() = t"1.toLo"
          interface.handle(Event.Edited(interface.field.input, t"1.toLo", 6, 4))
          interface.handle(Event.Key(Keypress.Tab))
          val id = engine.requests.size
          interface.handle(Event.Edited(interface.field.input, t"", 0, 5))
          interface.handle(Event.Submitted(interface.field.input, t"1.toLo"))

          val items =
            List
              ( Repl.CompletionItem(t"toLong", t"method", t"Long"),
                Repl.CompletionItem(t"toLower", t"method", t"String") )

          engine.answer(id, Repl.Reply.Completed(id, items))
          val decoration = interface.field.decoration()
          (interface.field.revision(), decoration.completions.nil, decoration.version)

      . assert(_ == (Unset, true, 5))

      test(m"/clear empties the transcript"):
        isolated:
          val (engine, interface) = fresh()
          interface.handle(Event.Submitted(interface.field.input, t"1 + 1"))
          interface.handle(Event.Submitted(interface.field.input, t"/clear"))
          (interface.transcript(), engine.submissions.size)

      . assert(_ == (Sequence(), 1))

      // An awaited entry is replaced where it stands, by position: the entries around it are the
      // very ones there were, and it is found again if it is not where it was put.
      test(m"a chunk of output changes its own entry and leaves the others as they were"):
        isolated:
          val (engine, interface) = fresh()
          interface.handle(Event.Submitted(interface.field.input, t"first()"))
          interface.handle(Event.Submitted(interface.field.input, t"second()"))
          interface.handle(Event.Submitted(interface.field.input, t"third()"))
          val before = interface.transcript()
          engine.push(Repl.Reply.Output(2, t"middle\n", Repl.stdoutStream))
          val after = interface.transcript()

          def same(ordinal: Ordinal): Boolean =
            before.at(ordinal).lay(false) { block => after.at(ordinal).lay(false)(_ eq block) }

          ( after.size, same(Prim), same(Ter), same(Sec),
            after.to[List].map { block => texts(List(block)).contains(t"middle") } )

      . assert(_ == (3, true, true, false, List(false, true, false)))

      test(m"entries awaited together are each settled in their own place, in any order"):
        isolated:
          val (engine, interface) = fresh()
          interface.handle(Event.Submitted(interface.field.input, t"first()"))
          interface.handle(Event.Submitted(interface.field.input, t"/nonsense"))
          interface.handle(Event.Submitted(interface.field.input, t"second()"))
          val ids = engine.submissions.map(_.id)
          val first = ids.head.or(0)
          val second = ids.last.or(0)
          engine.push(Repl.Reply.Output(second, t"late\n", Repl.stdoutStream))
          engine.answer(second, Repl.Reply.Failed(second, t"second settled"))
          engine.push(Repl.Reply.Output(first, t"early\n", Repl.stdoutStream))
          val during = interface.transcript().to[List].map(pendingEntry)
          engine.answer(first, Repl.Reply.Failed(first, t"first settled"))
          val entries = interface.transcript().to[List]

          ( during, entries.map(pendingEntry),
            entries.map { block => texts(List(block)).contains(t"first settled") },
            entries.map { block => texts(List(block)).contains(t"second settled") } )

      . assert:
          _ ==
            ( List(true, false, false), List(false, false, false), List(true, false, false),
              List(false, false, true) )

      test(m"an entry cleared while awaited does not come back, nor displace a later one"):
        isolated:
          val (engine, interface) = fresh()
          interface.handle(Event.Submitted(interface.field.input, t"cleared()"))
          interface.handle(Event.Submitted(interface.field.input, t"/clear"))
          interface.handle(Event.Submitted(interface.field.input, t"kept()"))
          val ids = engine.submissions.map(_.id)
          val cleared = ids.head.or(0)
          val kept = ids.last.or(0)
          val before = interface.transcript()
          engine.push(Repl.Reply.Output(cleared, t"unseen\n", Repl.stdoutStream))
          val streamed = interface.transcript()
          engine.answer(cleared, Repl.Reply.Failed(cleared, t"cleared settled"))
          val settled = interface.transcript()
          engine.push(Repl.Reply.Output(kept, t"seen\n", Repl.stdoutStream))
          val shown = texts(interface.transcript().to[List])
          engine.answer(kept, Repl.Reply.Failed(kept, t"kept settled"))
          val entries = interface.transcript().to[List]

          def untouched(entries: Sequence[Block]): Boolean =
            entries.size == 1 &&
              entries.head.lay(false) { block => before.head.lay(false)(_ eq block) }

          ( untouched(streamed), untouched(settled), shown.contains(t"seen"),
            shown.contains(t"unseen"), entries.size, entries.map(pendingEntry),
            texts(entries).contains(t"kept settled"), texts(entries).contains(t"cleared") )

      . assert(_ == (true, true, true, false, 1, List(false), true, false))

      test(m"/session asks the engine and notes the answer"):
        isolated:
          val (engine, interface) = fresh()
          interface.handle(Event.Submitted(interface.field.input, t"/session other"))

          val id =
            engine.requests.sweep { case Repl.Request.Session(id, t"other") => id }.head.or(0)

          val sessions = List(t"default", t"other")
          engine.answer(id, Repl.Reply.Session(id, t"other", sessions, Repl.SessionOutcome.Joined))
          texts(interface.transcript().to[List])

      . assert(_.contains(Repl.messages.switched(t"other")))

      test(m"the session a page is in is the chosen row of its list, and a press of another asks"):
        isolated:
          val (engine, interface) = fresh(ReplInterface.Options(navigation = true))
          interface.handle(Event.Submitted(interface.field.input, t"/session other"))

          val id =
            engine.requests.sweep { case Repl.Request.Session(id, t"other") => id }.head.or(0)

          val sessions = List(t"default", t"other")
          engine.answer(id, Repl.Reply.Session(id, t"other", sessions, Repl.SessionOutcome.Joined))

          val items: List[Block.Item] = interface.sessions().to[List].bind:
            case Block.Listing(_, items) => items
            case _                       => Nil

          items.head.let(_.action).let: action => interface.handle(Event.Pressed(action))
          val asked = engine.requests.sweep { case Repl.Request.Session(_, t"default") => true }

          (items.map(_.selected), items.map { item => texts(item.content) }, asked.size)

      . assert(_ == (List(false, true), List(t"default", t"other"), 1))

      test(m"submissions join the history and are persisted"):
        isolated:
          // Recorded newest-first, as elsewhere in this harness, and reversed when read.
          var persisted: List[Text] = Nil
          def persist(line: Text): Unit = persisted = line :: persisted
          val options = ReplInterface.Options(history = List(t"earlier"), persist = persist)
          val (engine, interface) = fresh(options)
          interface.handle(Event.Submitted(interface.field.input, t"1 + 1"))
          interface.handle(Event.Submitted(interface.field.input, t"1 + 1"))
          (interface.field.history(), persisted.reverse)

      . assert(_ == (Sequence(t"earlier", t"1 + 1"), List(t"1 + 1")))

      test(m"an unknown command is refused without troubling the engine"):
        isolated:
          val (engine, interface) = fresh()
          interface.handle(Event.Submitted(interface.field.input, t"/nonsense"))
          (engine.submissions.size, texts(interface.transcript().to[List]))

      . assert:
          case (0, text) => text.contains(Repl.messages.unknownCommand(t"/nonsense"))
          case _         => false

      test(m"closing the interface closes the engine"):
        isolated:
          val (engine, interface) = fresh()
          interface.handle(Event.Closed)
          engine.closed

      . assert(_ == true)

    suite(m"REPL TCP server"):
      given Scalac[3.9, Toolchain.Universe.Classfile] = Scalac(Nil)

      // A session keeps a warm compiler and every value its lines made, so one started for a
      // connection that asked for none by name is closed when the connection ends (see
      // `Sessions#release`); one that somebody named, or that another connection is on, is not.
      test(m"a session started for a connection is closed when the connection ends"):
        isolated:
          val sessions = Opened(Sessions())
          val connection = sessions.connection(_ => ())
          connection.respond(Repl.Request.Submit(1, t"1 + 1"))
          val before: Int = sessions.names.size
          connection.close()
          (before, sessions.names.size)

      . assert(_ == (1, 0))

      // The compiler a session keeps open has a thread of its own, which only retiring it
      // ends: so a session which ends retires its compiler, and so does a `Repl` let go.
      test(m"a session which ends retires its compiler"):
        isolated:
          val sessions = Opened(Sessions())
          val connection = sessions.connection(_ => ())
          connection.respond(Repl.Request.Submit(1, t"1 + 1"))

          val compiler: Optional[pyrocosm.CompilerSession] =
            sessions.session(connection.currentName).let(_.compiler)

          val before: Optional[Boolean] = compiler.let(_.alive)
          connection.close()
          (before, compiler.let(_.alive))

      . assert(_ == (true, false))

      test(m"closing every session retires the compiler of each"):
        isolated:
          val sessions = Opened(Sessions())
          val connection = sessions.connection(_ => ())
          connection.respond(Repl.Request.Create(1, t"kept"))
          connection.respond(Repl.Request.Submit(2, t"1 + 1"))

          val compiler: Optional[pyrocosm.CompilerSession] =
            sessions.session(t"kept").let(_.compiler)

          val before: Optional[Boolean] = compiler.let(_.alive)
          sessions.close()
          (before, compiler.let(_.alive))

      . assert(_ == (true, false))

      test(m"a compiler session which has died is retired, and its replacement is alive"):
        isolated:
          val repl = Opened(Repl())
          repl.react(1, t"val kept = 20")
          val first: Optional[pyrocosm.CompilerSession] = repl.compiler
          repl.sabotage()
          repl.react(2, t"kept + 1")
          val second: Optional[pyrocosm.CompilerSession] = repl.compiler
          (first.let(_.alive), first.let(_.retire()), second.let(_.alive))

      . assert(_ == (false, false, true))

      // One set of sessions is every front-end's (`FlameSessions`): what a line defines through
      // one connection is there for another which joins the session.
      test(m"what one connection defines in a session, another which joins it can use"):
        isolated:
          val sessions = Opened(Sessions())
          val first = sessions.connection(_ => ())
          val second = sessions.connection(_ => ())
          first.respond(Repl.Request.Create(1, t"shared"))
          first.respond(Repl.Request.Submit(2, t"val kept = 41"))
          second.respond(Repl.Request.Join(3, t"shared"))
          second.respond(Repl.Request.Submit(4, t"kept + 1"))

      . assert:
          case reply: Repl.Reply.Ran => valueOf(reply).let(_ == t"42").or(false)
          case _                     => false

      // A session the REST API starts is nobody's connection's, so the end of a connection
      // which joined it is not the end of it.
      test(m"a lasting session outlives a connection which joined it"):
        isolated:
          val sessions = Opened(Sessions())
          val name: Text = sessions.create(lasting = true)
          val connection = sessions.connection(_ => ())
          connection.respond(Repl.Request.Join(1, name))
          connection.close()
          sessions.names == List(name)

      . assert(_ == true)

      test(m"the daemon's sessions are one set, which stopping the service closes"):
        isolated:
          val name: Text = FlameSessions.sessions.create(lasting = true)
          FlameSessions.sessions.session(name).let(_.react(1, t"1 + 1"))

          val compiler: Optional[pyrocosm.CompilerSession] =
            FlameSessions.sessions.session(name).let(_.compiler)

          val before: (List[Text], Optional[Boolean]) = (FlameSessions.names, compiler.let(_.alive))
          FlameSessions.stop()
          (before == (List(name), true), FlameSessions.names, compiler.let(_.alive))

      . assert(_ == (true, Nil, false))

      test(m"the daemon's sessions are a service it always runs, on no port"):
        (FlameSessions.keyword, FlameSessions.always, FlameSessions.port, FlameSessions.bound)

      . assert(_ == (t"sessions", true, 0, Unset))

      test(m"a session started under a chosen name outlives the connection that started it"):
        isolated:
          val sessions = Opened(Sessions())
          val connection = sessions.connection(_ => ())
          connection.respond(Repl.Request.Create(1, t"kept"))
          connection.close()
          sessions.names

      . assert(_ == List(t"kept"))

      test(m"a session another connection has joined outlives the connection it was started for"):
        isolated:
          val sessions = Opened(Sessions())
          val first = sessions.connection(_ => ())
          val second = sessions.connection(_ => ())
          val name: Text = first.currentName
          second.respond(Repl.Request.Join(1, name))
          first.close()
          val joined: List[Text] = sessions.names
          second.close()
          (joined == List(name), sessions.names.size)

      . assert(_ == (true, 0))

      test(m"a connection can return to the session started for it after switching away"):
        isolated:
          val sessions = Opened(Sessions())
          val connection = sessions.connection(_ => ())
          val name: Text = connection.currentName
          connection.respond(Repl.Request.Submit(1, t"val kept = 41"))
          connection.respond(Repl.Request.Create(2, t"elsewhere"))
          connection.respond(Repl.Request.Join(3, name))
          connection.respond(Repl.Request.Submit(4, t"kept + 1"))

      . assert:
          case reply: Repl.Reply.Ran => valueOf(reply).let(_ == t"42").or(false)
          case _                     => false

      test(m"a request answered after its connection has ended starts no session"):
        isolated:
          val sessions = Opened(Sessions())
          val connection = sessions.connection(_ => ())
          connection.close()
          connection.respond(Repl.Request.Tokenize(1, t"1 + 1"))
          sessions.names.size

      . assert(_ == 0)

      // The type is the SINGLETON `2`, not `Int`: an expression line is bound as a `final val`, so
      // a constant expression keeps the constant type the compiler folds it to (see
      // `Repl.resultType`).
      test(m"a reply carries the value, type and highlighting"):
        isolated:
          val tcpPort = Port[Tcp]()
          val service = Opened(Sessions()).serve(tcpPort)
          val socket  = Wire.tcp(tcpPort)

          try socket.exchange(Repl.Request.Submit(1, t"1 + 1"))
          finally
            socket.close()
            service.stop()

      . assert:
          case reply: Repl.Reply.Ran =>
            valueOf(reply).let(_ == t"2").or(false) && reply.tpe.let(_.text == t"2").or(false)

          case _ =>
            false

      test(m"a quit request fulfils the server's quit signal"):
        isolated:
          val tcpPort  = Port[Tcp]()
          val sessions = Opened(Sessions())
          val service  = sessions.serve(tcpPort)
          val socket   = Wire.tcp(tcpPort)

          try
            socket.send(Repl.Request.Quit(0))

            // Wait (bounded) for the quit signal rather than blocking forever: the wait runs on
            // its own strand, and the test passes if it finishes within the timeout.
            val waiter = async(sessions.awaitQuit())
            safely(waiter.await(5*Second)).present
          finally
            socket.close()
            service.stop()

      . assert(_ == true)

      test(m"a message sent over a UNIX domain socket is answered"):
        isolated:
          val directory: Path on Linux =
            temporaryDirectory/Uuid()(using capricious.Random.secure)

          directory.create[Directory]()
          val socketPath: Text = (directory/t"repl.sock").encode
          val service = Opened(Sessions()).serve(socketPath)
          val socket  = Wire.domain(socketPath)

          try socket.exchange(Repl.Request.Submit(3, t"6 * 7"))
          finally
            socket.close()
            service.stop()

      . assert:
          case reply: Repl.Reply.Ran => valueOf(reply).let(_ == t"42").or(false)
          case _                     => false

      test(m"sessions are independent and each has a distinct name"):
        isolated:
          val sessions = Opened(Sessions())
          val a = sessions.create()
          val b = sessions.create()

          def session(name: Text) =
            sessions.session(name).or(panic(m"the session just created is missing"))

          session(a).interpret(t"val marker = 111")

          ( a != b && sessions.names.has(a) && sessions.names.has(b),
            session(a).interpret(t"marker"),
            session(b).interpret(t"marker") )

      . assert:
          case (true, Repl.Outcome.Ran(_, _, _, _, _), Repl.Outcome.Rejected(_))  => true
          case _                                                                  => false

      // A session's name is Pyrocosm's to issue (`pyrocosm.Names`), so that nothing else on the
      // machine, another tool's run or build among them, is called the same; in a test, which
      // is no tool's daemon, the names are kept in memory.
      test(m"a session's name is held for Flame until the session is forgotten"):
        isolated:
          def held(name: Text): Boolean = pyrocosm.Names.shared.held.exists: entry =>
            entry.name == name && entry.tool == t"flame"

          val sessions = Opened(Sessions())
          val connection = sessions.connection(_ => ())
          val name: Text = connection.currentName
          val before: Boolean = held(name)
          connection.close()
          (before, sessions.names, held(name))

      . assert(_ == (true, Nil, false))

      test(m"closing the sessions gives back the name of each"):
        isolated:
          def held(name: Text): Boolean = pyrocosm.Names.shared.held.exists(_.name == name)
          val sessions = Opened(Sessions())
          val issued: Text = sessions.create(lasting = true)
          val opening: Sessions.Opening = sessions.open(t"names-chosen")
          val before: (Boolean, Boolean) = (held(issued), held(t"names-chosen"))
          sessions.close()
          (opening, before, held(issued), held(t"names-chosen"))

      . assert(_ == (Sessions.Opening.Created, (true, true), false, false))

      // The other holder is the system's first process, which stands for another tool's daemon:
      // it is running, and it is not this one.
      test(m"a session is not opened under a name another process holds"):
        isolated:
          val other: pyrocosm.Names = pyrocosm.Names(Unset, pid = 1L)
          other.claim(t"names-elsewhere", t"fume")
          val sessions = Opened(Sessions())
          val connection = sessions.connection(_ => ())

          try
            val created = connection.respond(Repl.Request.Create(1, t"names-elsewhere"))
            val switched = connection.respond(Repl.Request.Session(2, t"names-elsewhere"))
            (created, switched, sessions.names)
          finally
            connection.close()
            other.release(t"names-elsewhere")

      . assert:
          case ( Repl.Reply.Session(1, t"", _, Repl.SessionOutcome.Taken),
                 Repl.Reply.Session(2, t"", _, Repl.SessionOutcome.Taken),
                 Nil ) =>
            true

          case _ =>
            false

      test(m"a Session request switches the connection and lists sessions"):
        isolated:
          val directory: Path on Linux =
            temporaryDirectory/Uuid()(using capricious.Random.secure)

          directory.create[Directory]()
          val socketPath: Text = (directory/t"repl2.sock").encode
          val sessions = Opened(Sessions())
          val service = sessions.serve(socketPath)
          val socket  = Wire.domain(socketPath)

          try
            // Connecting auto-starts a session; querying reports it plus the list.
            socket.exchange(Repl.Request.Session(1, t""))
          finally
            socket.close()
            service.stop()

      . assert:
          case Repl.Reply.Session(_, name, names, Repl.SessionOutcome.Created) =>
            name != t"" && names.has(name)

          case _ =>
            false

      // Naming a session that does not exist STARTS it under that name (`/session work`), reported
      // as `Created`; naming it again merely switches (`Joined`).
      test(m"a Session request naming an unknown session starts it under that name"):
        isolated:
          val tcpPort = Port[Tcp]()
          val service = Opened(Sessions()).serve(tcpPort)
          val socket  = Wire.tcp(tcpPort)

          try
            val first  = socket.exchange(Repl.Request.Session(1, t"work"))
            val second = socket.exchange(Repl.Request.Session(2, t"work"))
            (first, second)
          finally
            socket.close()
            service.stop()

      . assert:
          case ( Repl.Reply.Session(1, t"work", names, Repl.SessionOutcome.Created),
                 Repl.Reply.Session(2, t"work", _, Repl.SessionOutcome.Joined) ) =>
            names.has(t"work")

          case _ =>
            false

      // `--create work` starts a new session; a second `--create work` must FAIL (name taken),
      // reported as `Exists` without switching.
      test(m"a Create request starts a new session, and fails if the name is taken"):
        isolated:
          val tcpPort = Port[Tcp]()
          val service = Opened(Sessions()).serve(tcpPort)
          val socket  = Wire.tcp(tcpPort)

          try
            val first  = socket.exchange(Repl.Request.Create(1, t"work"))
            val second = socket.exchange(Repl.Request.Create(2, t"work"))
            (first, second)
          finally
            socket.close()
            service.stop()

      . assert:
          case ( Repl.Reply.Session(1, t"work", _, Repl.SessionOutcome.Created),
                 Repl.Reply.Session(2, _, _, Repl.SessionOutcome.Exists) ) =>
            true

          case _ =>
            false

      // `--join work` joins an existing session; joining one that does not exist must FAIL
      // (`Missing`) and create nothing.
      test(m"a Join request joins an existing session, and fails if there is none"):
        isolated:
          val tcpPort = Port[Tcp]()
          val service = Opened(Sessions()).serve(tcpPort)
          val socket  = Wire.tcp(tcpPort)

          try
            val missing = socket.exchange(Repl.Request.Join(1, t"work"))
            socket.exchange(Repl.Request.Create(2, t"work"))
            val joined  = socket.exchange(Repl.Request.Join(3, t"work"))
            val names   = socket.exchange(Repl.Request.SessionList(4))
            (missing, joined, names)
          finally
            socket.close()
            service.stop()

      . assert:
          case ( Repl.Reply.Session(1, _, _, Repl.SessionOutcome.Missing),
                 Repl.Reply.Session(3, t"work", _, Repl.SessionOutcome.Joined),
                 Repl.Reply.SessionList(4, sessions) ) =>
            sessions == List(t"work")

          case _ =>
            false

      // The reifier (one dotc context) is shared by a submission's diagnostic rendering and a
      // completion's signature rendering, which the socket server runs concurrently. Unserialised,
      // two first-time `semanticImports` builds corrupted a package scope and one thread looped
      // forever: this drives both at once, repeatedly, and must return.
      test(m"a concurrent completion and diagnostic on one session both return"):
        isolated:
          val repl = Opened(Repl())
          repl.react(0, t"import soundness.*")
          var stuck: Boolean = false

          (1 to 3).each: round =>
            val complete: Runnable = caps.unsafe.unsafeAssumePure: () =>
              repl.completionsAt(t"List(1, 2, 3).m", 14)
              ()

            val submit: Runnable = caps.unsafe.unsafeAssumePure: () =>
              repl.react(round, t"val n: Int = \"hello\"")
              ()

            val completing = new Thread(complete)
            val submitting = new Thread(submit)
            completing.setDaemon(true); submitting.setDaemon(true)
            completing.start(); submitting.start()
            completing.join(120000L); submitting.join(120000L)
            if completing.isAlive || submitting.isAlive then stuck = true

          !stuck

      . assert(_ == true)

      // A session's ambient `WorkingDirectory`/`Environment`/`System` (see `ReplContext`) reflect
      // the values filed for it — the client's — and `System`'s `user.dir` follows the working
      // directory.
      test(m"the ambient WorkingDirectory, Environment and System are the client's"):
        isolated:
          val repl = Opened(Repl())

          val values =
            ReplContext.Values(t"/tmp/flame-client", Map(t"FLAME_TEST_VARIABLE" -> t"present"))

          ReplContext.set(repl.session, values)

          repl.react(0, t"/set experimental")
          repl.react(0, t"import soundness.*")

          repl.interpret
            ( t"(summon[WorkingDirectory].directory(), " +
              t"summon[Environment].variable(t\"FLAME_TEST_VARIABLE\"), " +
              t"summon[System](t\"user.dir\"))" )

      . assert:
          case Repl.Outcome.Ran(_, value, _, _, _) =>
            shown(value).let(_.contains(t"/tmp/flame-client")).or(false) &&
              shown(value).let(_.contains(t"present")).or(false)

          case _ =>
            false

      // The ambient givens are conditional, so a user's own `given` on an earlier line (in scope
      // through the history import, an inner level) — or an import of Soundness's — wins outright.
      test(m"a user-defined WorkingDirectory overrides the ambient one"):
        isolated:
          val repl = Opened(Repl())
          ReplContext.set(repl.session, ReplContext.Values(t"/tmp/flame-client", Map()))
          repl.react(0, t"/set experimental")
          repl.react(0, t"import soundness.*")
          repl.react(1, t"given mine: WorkingDirectory = () => t\"/mine\"")
          repl.interpret(t"summon[WorkingDirectory].directory()")

      . assert:
          case Repl.Outcome.Ran(_, value, _, _, _) =>
            shown(value).let(_.contains(t"/mine")).or(false)
          case _                                   => false

      // `emptyEnvironment` answers `Unset` (rendered `○`) where the ambient one would give a path;
      // and the line ran — no ambiguity between the two givens.
      test(m"an imported Soundness Environment given overrides the ambient one without ambiguity"):
        isolated:
          val repl = Opened(Repl())
          repl.react(0, t"/set experimental")
          repl.react(0, t"import soundness.*")
          repl.react(1, t"import environments.emptyEnvironment")
          repl.interpret(t"summon[Environment].variable(t\"HOME\")")

      . assert:
          case Repl.Outcome.Ran(_, value, _, _, _) => shown(value).let(_.contains(t"○")).or(false)
          case _                                   => false

      // Over the wire: a `Context` request files the connecting client's values on its session.
      test(m"a Context request makes the client's working directory ambient in its session"):
        isolated:
          val tcpPort = Port[Tcp]()
          val service = Opened(Sessions()).serve(tcpPort)
          val socket  = Wire.tcp(tcpPort)

          try
            socket.exchange(Repl.Request.Session(1, t""))
            val pairs = List(Repl.Pair(t"K", t"v"))
            socket.send(Repl.Request.Context(2, t"/tmp/flame-over-the-wire", pairs))
            socket.exchange(Repl.Request.Submit(3, t"/set experimental"))
            socket.exchange(Repl.Request.Submit(4, t"import soundness.*"))
            socket.exchange(Repl.Request.Submit(5, t"summon[WorkingDirectory].directory()"))
          finally
            socket.close()
            service.stop()

      . assert:
          case reply: Repl.Reply.Ran =>
            valueOf(reply).let(_.contains(t"/tmp/flame-over-the-wire")).or(false)

          case _ =>
            false

      // stdout and stderr are both captured, in the order they interleaved, and a reply locates
      // each run by stream (`spans`) within the plain `output`, so the front-ends can shade them
      // apart.
      test(m"stdout and stderr are captured in order, as separate spans"):
        isolated:
          Opened(Repl()).react(0, t"println(\"a\"); System.err.println(\"b\"); println(\"c\")")

      . assert:
          case Repl.Reply.Ran(_, _, output, _, _, _, _, spans, _) =>
            val expected =
              List
                ( Repl.OutputSpan(t"out", 0, 2),
                  Repl.OutputSpan(t"err", 2, 2),
                  Repl.OutputSpan(t"out", 4, 2) )

            output == t"a\nb\nc\n" && spans == expected

          case _ =>
            false

      // The ambient `Stdio` (see `ReplStdio`) routes `Err` to the captured stderr as well.
      test(m"Err.println is captured as stderr"):
        isolated:
          val repl = Opened(Repl())
          repl.react(0, t"/set experimental")
          repl.react(0, t"import soundness.*")
          repl.react(1, t"Err.println(t\"oops\")")

      . assert:
          case Repl.Reply.Ran(_, _, output, _, _, _, _, spans, _) =>
            output.contains(t"oops") && spans.exists(_.stream == t"err") &&
              !spans.exists(_.stream == t"out")

          case _ =>
            false

      // A rejected line's highlight carries the error's span, mapped from the wrapped source back
      // into the line's own coordinates (`Repl.userSpan`) and split into marked tokens
      // (`Repl.mark`): here exactly the offending `"hello"`.
      test(m"a type error's span is marked on the rejected line's tokens"):
        isolated:
          Opened(Repl()).react(0, t"val n: Int = \"hello\"")

      . assert:
          case Repl.Reply.Rejected(_, _, tokens, _) =>
            val marked = tokens.filter(_.mark.present)
            marked.map(_.text).join == t"\"hello\"" && !marked.exists(_.mark != Repl.errorMark)

          case _ =>
            false

      // A span on the SECOND line of a multi-line submission lands on that line's tokens.
      test(m"a span on a later line of a multi-line submission is marked there"):
        isolated:
          Opened(Repl()).react(0, t"def f: Int =\n  1 + \"x\"")

      . assert:
          case Repl.Reply.Rejected(_, _, tokens, _) =>
            val marked = tokens.filter(_.mark.present).map(_.text).join
            marked.contains(t"\"x\"") && !marked.contains(t"def")

          case _ =>
            false

      // `userSpan` arithmetic: the first user line is shifted by the indent AND the binding prefix,
      // later lines by the indent alone; a span before the body, or past it, is dropped.
      test(m"userSpan maps wrapped coordinates back to the user's line"):
        val body = 5

        // A span on one wrapped line, from column `start` to column `end`.
        def area(line: Int, start: Int, end: Int): Span =
          val first = Ordinal.zerary(line)
          Span.area(first, Ordinal.zerary(start), first, Ordinal.zerary(end))

        def coordinates(span: Span): (Optional[Int], Optional[Int], Optional[Int]) =
          (span.startLine.let(_.n0), span.startColumn.let(_.n0), span.endColumn.let(_.n0))

        val onFirst  = Repl.userSpan(area(5, 2 + 8 + 3, 2 + 8 + 7), body, 2, 8, 2)
        val onSecond = Repl.userSpan(area(6, 4, 6), body, 2, 8, 2)
        val before   = Repl.userSpan(area(1, 0, 3), body, 2, 8, 2)
        val after    = Repl.userSpan(area(9, 0, 3), body, 2, 8, 2)

        (onFirst.let(coordinates), onSecond.let(coordinates), before.present, after.present)

      . assert(_ == ((0, 3, 7), (1, 2, 4), false, false))

      // A `HistoryEntry` — the record the client appends to the project's history file for each
      // submitted prompt — round-trips through BinTEL (a bare `Text` will not encode at the top
      // level, so the line is wrapped in this struct).
      test(m"a HistoryEntry round-trips through BinTEL"):
        isolated:
          val data: Data = Repl.HistoryEntry(t"import soundness.*").bintel
          Bintel.read[Repl.HistoryEntry](data)

      . assert:
          case Repl.HistoryEntry(t"import soundness.*") => true
          case _                                        => false

      // A `SessionList` request only reports; it must not create a session (as an empty `Session`
      // request would through the connection's lazy current session), so a `--session` completion
      // can enumerate the joinable sessions without leaving throwaways behind.
      test(m"a SessionList request lists sessions without creating one"):
        isolated:
          val tcpPort = Port[Tcp]()
          val service = Opened(Sessions()).serve(tcpPort)
          val socket  = Wire.tcp(tcpPort)

          try
            val before = socket.exchange(Repl.Request.SessionList(1))
            val second = socket.exchange(Repl.Request.SessionList(2))
            socket.exchange(Repl.Request.Session(3, t"work"))
            val after  = socket.exchange(Repl.Request.SessionList(4))
            (before, second, after)
          finally
            socket.close()
            service.stop()

      . assert:
          case ( Repl.Reply.SessionList(1, Nil),
                 Repl.Reply.SessionList(2, Nil),
                 Repl.Reply.SessionList(4, names) ) =>
            names == List(t"work")

          case _ =>
            false

      test(m"a completion request returns matching completions"):
        isolated:
          val tcpPort = Port[Tcp]()
          val service = Opened(Sessions()).serve(tcpPort)
          val socket  = Wire.tcp(tcpPort)

          try socket.exchange(Repl.Request.Complete(1, t"List(1, 2, 3).m", 15))
          finally
            socket.close()
            service.stop()

      . assert:
          case Repl.Reply.Completed(_, items) => items.exists(_.name.contains(t"map"))
          case _                              => false

      // A tokenize reply carries the scope the unfinished line has opened — computed on the
      // connection's session (created by the first submission), so it sees that session's history.
      test(m"a tokenize request reports the scope an unfinished line has opened"):
        isolated:
          val tcpPort = Port[Tcp]()
          val service = Opened(Sessions()).serve(tcpPort)
          val socket  = Wire.tcp(tcpPort)

          try
            socket.exchange(Repl.Request.Submit(1, t"val xs = scala.List(1, 2)"))
            socket.exchange(Repl.Request.Tokenize(2, t"xs.map { y =>\n  "))
          finally
            socket.close()
            service.stop()

      . assert:
          case Repl.Reply.Tokenized(2, _, true, false, binding :: Nil) => binding match
            case Repl.ScopeBinding(name, tpe, false, _) => name == t"y" && tpe == t"Int"
            case _                                      => false

          case _ =>
            false

    suite(m"session priming"):
      given Scalac[3.9, Toolchain.Universe.Classfile] = Scalac(Nil)

      // A connection to a session of its own, in sessions that are warmed up, and what the
      // connection has been sent so far, oldest first.
      def primed()(using Monitor, System, Probate)
      :   (Sessions[3.9]#Connection, () => List[Repl.Reply]) =

        val sessions = Opened(Sessions[3.9](Repl.Rendering.plain, frontend = true))
        val lock = Mutex()
        var sent: List[Repl.Reply] = Nil
        val connection = sessions.connection: reply => lock { sent = reply :: sent }
        connection.respond(Repl.Request.Session(1, t""))
        (connection, () => lock(sent.reverse))

      def finished(replies: List[Repl.Reply]): Boolean =
        replies.exists { case Repl.Reply.Warming(_, done, total) => done == total; case _ => false }

      // Priming is another thread's work, so its end is awaited: that, or a generous deadline.
      def rising(values: List[Int]): Boolean = values match
        case first :: second :: rest => first <= second && rising(second :: rest)
        case _                       => true

      def settled(sent: () => List[Repl.Reply])(using Monitor): List[Repl.Reply] =
        var waited: Int = 0

        while !finished(sent()) && waited < 120000 do
          snooze(50*Milli(Second))
          waited += 50

        sent()

      test(m"a primed session reports its progress from nothing to done"):
        isolated:
          val (_, sent) = primed()
          settled(sent).sweep { case Repl.Reply.Warming(_, done, total) => (done, total) }

      . assert: steps =>
          steps.head.lay(false) { (done, total) => done == 0 && total > 0 } &&
            steps.last.lay(false) { (done, total) => done == total } &&
            rising(steps.map(_(0)))

      test(m"priming leaves no trace in the session"):
        isolated:
          val (connection, sent) = primed()
          settled(sent)
          val plain = Opened(Repl.make[3.9](Repl.Prelude.empty))
          (connection.respond(Repl.Request.Submit(2, t"1 + 1")), plain.react(2, t"1 + 1"))

      . assert:
          case (primed: Repl.Reply.Ran, unprimed: Repl.Reply.Ran) =>
            valueOf(primed) == valueOf(unprimed) && valueOf(primed).present &&
              primed.tpe == unprimed.tpe && primed.name == unprimed.name && primed.name.present

          case _ =>
            false

      test(m"a line submitted while the session is priming still runs"):
        isolated:
          val (connection, _) = primed()
          connection.respond(Repl.Request.Submit(2, t"40 + 2"))

      . assert:
          case reply: Repl.Reply.Ran => valueOf(reply).lay(false)(_.contains(t"42"))
          case _                     => false

      test(m"a setting changed in a primed session is followed by a line that runs"):
        isolated:
          val (connection, sent) = primed()
          settled(sent)
          connection.respond(Repl.Request.Submit(2, t"/set experimental"))
          connection.respond(Repl.Request.Submit(3, t"40 + 2"))

      . assert:
          case reply: Repl.Reply.Ran => valueOf(reply).lay(false)(_.contains(t"42"))
          case _                     => false

    suite(m"Command line"):
      test(m"every status of Flame's own is in 32–99, and no two are the same"):
        pyrocosm.Harness.statuses(statuses)

      . assert(_ == Nil)

      test(m"Flame has a web front-end to serve, behind the hub unless it is given a port"):
        Flame.web.let(_.port)

      . assert(_ == 0)

      test(m"Flame declares the six statuses its commands end with"):
        statuses.map(_.code)

      . assert(_ == List(32, 33, 34, 35, 36, 37))

    suite(m"Configuration"):
      def sourced[value](value: value, origin: pyrocosm.Tool.Origin)
      :   Optional[pyrocosm.Tool.Sourced[value]] =

        pyrocosm.Tool.Sourced(value, origin)

      import filesystemOptions.deleteRecursively
      import pyrocosm.Tool.Origin

      test(m"a list from a file is what a launch starts with when no flag names a setting"):
        Workspace.chosen(Nil, sourced(List(t"experimental", t"async"), Origin.Project))

      . assert(_ == List(t"experimental", t"async"))

      test(m"a flag which names a setting replaces the list a file configures"):
        Workspace.chosen(List(t"feature"), sourced(List(t"experimental"), Origin.Project))

      . assert(_ == List(t"feature"))

      test(m"a flag which names a setting is added to the list the command line gives"):
        val listed: List[Text] = List(t"experimental", t"feature")
        Workspace.chosen(List(t"feature"), sourced(listed, Origin.Invocation))

      . assert(_ == List(t"feature", t"experimental"))

      test(m"with no flag and no list, a launch starts with nothing"):
        Workspace.chosen(Nil, Unset)

      . assert(_ == Nil)

      test(m"a configured session to join is joined when no flag is given"):
        sessionIntent(Nil, sourced(t"shared", Origin.User), Unset)

      . assert(_ == SessionIntent.Join(t"shared"))

      test(m"the project's session wins over the user's, whichever it asks for"):
        sessionIntent(Nil, sourced(t"shared", Origin.User), sourced(t"scratch", Origin.Project))

      . assert(_ == SessionIntent.Create(t"scratch"))

      test(m"one file which names both a session to join and one to create is not valid"):
        sessionIntent(Nil, sourced(t"shared", Origin.Project), sourced(t"scratch", Origin.Project))

      . assert:
          case SessionIntent.Invalid(_, _, filed) => filed
          case _                                  => false

      test(m"the history a project kept in its repository is read once, into its new file"):
        val directory: Path on Linux =
          temporaryDirectory/Uuid()(using capricious.Random.secure)

        directory.create[Directory]()
        val former: Text = (directory/t"former").encode
        val file: Text = (directory/t"state"/t"history").encode

        try
          History.append(former, t"first")
          History.append(former, t"second")
          val moved: List[Text] = History.open(file, 100, former)
          History.append(former, t"written to the former file afterwards")
          History.append(file, t"third")
          (moved, History.open(file, 100, former), History.load(former).has(t"third"))
        finally
          safely(directory.wipe())

      . assert(_ == (List(t"first", t"second"), List(t"first", t"second", t"third"), false))

      test(m"a history over its limit is cut to its most recent entries where it is kept"):
        val directory: Path on Linux =
          temporaryDirectory/Uuid()(using capricious.Random.secure)

        directory.create[Directory]()
        val file: Text = (directory/t"history").encode

        try
          List(t"one", t"two", t"three").each(History.append(file, _))
          (History.open(file, 2), History.load(file))
        finally
          safely(directory.wipe())

      . assert(_ == (List(t"two", t"three"), List(t"two", t"three")))

      def environment(variables: (Text, Text)*): Environment = new Environment:
        def variable(name: Text): Optional[Text] = Map(variables*).at(name)

      test(m"a developer switch is on when its variable is set, and not empty"):
        Repl.Switches.of(environment(t"FLAME_COLD_PROBES" -> t"1", t"FLAME_EAGER_ADVICE" -> t""))

      . assert(_ == Repl.Switches(coldProbes = true))

      test(m"FLAME_COLD compiles cold, and leaves a session unprimed"):
        Repl.Switches.of(environment(t"FLAME_COLD" -> t"1"))

      . assert(_ == Repl.Switches(cold = true, unprimed = true))

    suite(m"REPL block captures outside references"):
      given Scalac[3.9, Toolchain.Universe.Classfile] = Scalac(Nil)

      test(m"a lifted def can reference a value from the enclosing scope"):
        isolated:
          val base = 100

          val repl = Repl[3.9]:
            def shifted(n: Int): Int = n + base

          Opened(repl)

          repl.interpret(t"shifted(5)")

      . assert:
          case Repl.Outcome.Ran(_, value, _, _, _) => shown(value).let(_ == t"105").or(false)
          case _                                   => false

      test(m"a lifted def captures an enclosing method parameter"):
        def session(base: Int): Repl.Outcome = isolated:
          val repl = Repl[3.9]:
            def plus(n: Int): Int = n + base

          Opened(repl)

          repl.interpret(t"plus(2)")

        session(40)

      . assert:
          case Repl.Outcome.Ran(_, value, _, _, _) => shown(value).let(_ == t"42").or(false)
          case _                                   => false

      test(m"a lifted def can reference both a block binding and an outside value"):
        isolated:
          val base = 100

          val repl = Repl[3.9]:
            val offset = 5
            def total: Int = offset + base

          Opened(repl)

          repl.interpret(t"total")

      . assert:
          case Repl.Outcome.Ran(_, value, _, _, _) => shown(value).let(_ == t"105").or(false)
          case _                                   => false

      test(m"a lifted def references a field of an enclosing object, tracking changes"):
        isolated:
          ReplFixture.greeting = "hi"     // length 2; then mutated to "changed" (7)
          ReplFixture.session

      . assert:
          case (Repl.Outcome.Ran(_, before, _, _, _), Repl.Outcome.Ran(_, after, _, _, _)) =>
            shown(before).let(_ == t"2").or(false) && shown(after).let(_ == t"7").or(false)

          case _ =>
            false

      test(m"a lifted def can write back to a host var"):
        isolated:
          var tally = 1

          val repl = Repl[3.9]:
            def bump(): Unit = tally = tally + 10

          Opened(repl)

          repl.interpret(t"bump()")
          repl.interpret(t"bump()")
          tally

      . assert(_ == 21)

      test(m"a lifted import is in scope for a lifted def and for later lines"):
        isolated:
          val repl = Repl[3.9]:
            import scala.collection.mutable.ListBuffer
            def make: ListBuffer[Int] = ListBuffer(1, 2, 3)

          Opened(repl)

          repl.interpret(t"make.sum")               // lifted def uses the import
          repl.interpret(t"ListBuffer(9, 9).sum")   // a later line uses it directly

      . assert:
          case Repl.Outcome.Ran(_, value, _, _, _) => shown(value).let(_ == t"18").or(false)
          case _                                   => false

      test(m"a block-local var can be reassigned from a REPL line"):
        isolated:
          val repl = Repl[3.9]:
            var counter = 10

          Opened(repl)

          repl.interpret(t"counter = counter + 5")
          repl.interpret(t"counter")

      . assert:
          case Repl.Outcome.Ran(_, value, _, _, _) => shown(value).let(_ == t"15").or(false)
          case _                                   => false
