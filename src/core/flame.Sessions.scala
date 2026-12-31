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

import ambience.*
import anthology.*
import anticipation.*
import coaxial.*
import contingency.*
import denominative.*
import gossamer.*
import hellenism.*
import murmuration.to
import obligatory.*
import parasite.*
import prepositional.*
import pyrocosm.Names
import rudiments.*
import rudiments.sortingAlgorithms.timsort
import socketBackends.javaBaseSockets
import stratiform.*
import symbolism.*
import urticose.*
import vacuous.*
import zephyrine.*

// A named collection of independent REPL sessions served over one socket. Each connection is bound
// to a "current" session (a `Repl`), auto-assigned a fresh session on connect, under a name
// Pyrocosm issues, and may switch to any existing session with a `/session` command. This is the
// multi-session server that wraps the per-session engine (`Repl`); the socket protocol
// (`serve`/`converse`/`respond`) used to live on `Repl` itself, back when there was exactly one
// shared session.
object Sessions:
  // Vouches that `value`'s tracked captures do not outlive their scope, discarding its capture
  // set (Soundness's codec-thunk seal idiom, rep/DECISIONS.md). The explicitly
  // capture-polymorphic parameter (`value^`) stops a pure expected type propagating into the
  // type argument, which would instead demand purity of the argument itself.
  private def vouchPure[value](value: value^): value = caps.unsafe.unsafeAssumePure(value)

  // The tool whose sessions these are, as Pyrocosm's record of the machine's names has it.
  private val tool: Text = t"flame"

  // What became of asking for a session under a name somebody chose (`Sessions#open`): it was
  // started; or there is one of that name here already; or the name is another tool's on this
  // machine, a run's or a build's or a session's of another daemon, and no session was started.
  enum Opening:
    case Created, Exists, Taken

  // What became of asking for a session to be closed (`Sessions#end`): it was closed; or there
  // is none of that name; or a connection is on it, whose session it is to leave, and it was
  // left as it was.
  enum Ending:
    case Closed, Missing, Held

// `frontend` says the connections are a front-end's, which shows what the server pushes of its own
// accord, rather than a client's that expects only answers to what it asked. Each session a
// connection opens is then warmed up in the background (see `Repl#prime`), its progress pushed as
// `Reply.Warming`; and a line that fails for want of a given is rejected at once, the advice on it
// following as a `Reply.Advised` (see `Repl#react`) instead of holding the rejection up.
// `switches` are the developer switches every session it opens is given (`Repl.Switches`).
//
// `render` and `switches` are what a session is made with unless the connection which starts it
// says otherwise (`connection`): where front-ends of several kinds share one `Sessions`, as a
// daemon's terminals and pages do, a session is its maker's, which is who it prints for.
class Sessions[version <: Scalac.Versions]
  ( render:   Repl.Rendering = Repl.Rendering.plain,
    frontend: Boolean        = false,
    switches: Repl.Switches  = Repl.Switches.process )
  ( using scalac:      Scalac[version, Toolchain.Universe.Classfile],
          classloader: Classloader,
          temporary:   TemporaryDirectory ):

  // The sessions, by name: a table written in place, so that one is added or forgotten without
  // the rest being copied. It, `holders` and `anonymous` are read and written under `lock`, which
  // is what keeps the three in step; each is entered for one operation at a time.
  private val registry: Registry.Shared[Text, Repl[version]] = Registry.Shared()
  private val lock:     Mutex                                = Mutex()

  // How many connections are on each session, and which sessions were started for a connection
  // that asked for none by name (`create`). Such a session is its connection's own, so it is
  // closed when the last connection on it has gone (see `release`): a session keeps a warm
  // compiler, a class loader and every value its lines made, and one left behind by each client
  // that ever connected is what a long-lived server would otherwise fill up with. A session
  // started under a name somebody chose stays until the server stops, to be joined again.
  private val holders:   Registry.Shared[Text, Int]     = Registry.Shared()
  private val anonymous: Registry.Shared[Text, Boolean] = Registry.Shared()
  private val quit:      Promise[Unit]                  = Promise()

  // Fulfilled when a connected client sends a `Quit` request; the server host `attend`s it to block
  // until then and shut down cleanly.
  def awaitQuit()(using Monitor): Unit = quit.attend()

  // Every session's name, sorted — for the startup display and `/session` tab-completion.
  def names: List[Text] = lock(registry(_.keys).to[List].order(_.s))

  def session(name: Text): Optional[Repl[version]] = lock(registry(_.probe(name, Unset)))

  // Registers a fresh session under a name Pyrocosm issues, as `brave-otter`, which nothing else
  // on the machine is called, whichever tool's it is (`Names`), and returns it; it is
  // asked for under the
  // lock, so that no session is opened under the name (`open`) before this one is registered. It
  // is made as `rendering` and `developer` say, which are this registry's own unless its maker's
  // are given. A `lasting` one is nobody's own, and is not closed when the last connection to
  // have joined it has gone: what the REST API starts, which holds no connection.
  def create
    ( rendering: Repl.Rendering = render,
      developer: Repl.Switches  = switches,
      lasting:   Boolean        = false )
  :   Text =

    lock:
      val name: Text = Names.shared.issue(Sessions.tool)
      val repl: Repl[version] = Repl.make[version](Repl.Prelude.empty, rendering, developer)
      registry(_.put(name, repl))
      if !lasting then anonymous(_.put(name, true))
      name

  // Notes that one more connection is on the session `name`.
  private def hold(name: Text): Unit =
    lock { holders { holders => holders.put(name, holders.lookup(name, 0) + 1) } }

  // Notes that one connection fewer is on the session `name`, and closes the session if that was
  // the last and nobody named it. The session is forgotten under the lock, where its name is
  // given back too, and closed outside it: closing waits for a compile in flight.
  private def release(name: Text): Unit =
    val abandoned: Optional[Repl[version]] = lock:
      val remaining: Int = holders: holders =>
        val fewer: Int = (holders.lookup(name, 1) - 1).max(0)
        holders.put(name, fewer)
        fewer

      if remaining > 0 || !anonymous(_.lookup(name, false)) then Unset else
        val forgotten: Optional[Repl[version]] = registry(_.pull(name, Unset))
        if forgotten.present then Names.shared.release(name)
        forgotten

    abandoned.let(_.dispose())

  // Registers a fresh session under the given `name` — the one a client asked for with `--session`
  // or `/session` — unless one of that name already exists, or the name is held by another
  // daemon on this machine: the name is claimed (`Names`), so that it is issued to nothing else
  // while the session lasts. What is `Created` is as `create` makes one.
  def open
    ( name: Text, rendering: Repl.Rendering = render, developer: Repl.Switches = switches )
  :   Sessions.Opening =

    lock:
      if registry(_.holds(name)) then Sessions.Opening.Exists
      else if !Names.shared.claim(name, Sessions.tool) then Sessions.Opening.Taken
      else
        val repl: Repl[version] = Repl.make[version](Repl.Prelude.empty, rendering, developer)
        registry(_.put(name, repl))
        Sessions.Opening.Created

  // How many connections are on the session `name`.
  def holding(name: Text): Int = lock(holders(_.lookup(name, 0)))

  // Closes the session `name` and forgets it, giving its name back, unless a connection is on
  // it: for whoever started a session which is nobody's own (`create`, as `lasting`), and has
  // done with it. As in `release`, it is forgotten under the lock and closed outside it.
  def end(name: Text): Sessions.Ending =
    val found: Optional[Repl[version]] | Sessions.Ending = lock:
      if !registry(_.holds(name)) then Sessions.Ending.Missing
      else if holders(_.lookup(name, 0)) > 0 then Sessions.Ending.Held
      else
        val forgotten: Optional[Repl[version]] = registry(_.pull(name, Unset))
        anonymous(_.pull(name, false))
        holders(_.pull(name, 0))
        if forgotten.present then Names.shared.release(name)
        forgotten

    found match
      case ending: Sessions.Ending => ending

      case repl: Repl[?] =>
        repl.dispose()
        Sessions.Ending.Closed

      case _ =>
        Sessions.Ending.Missing

  // Closes every session (see `Repl#close`) and forgets them all, giving the name of each back:
  // without this, each session's warm compiler stays alive for as long as the process does.
  def close(): Unit =
    val closing: List[Repl[version]] = lock:
      val all: List[Repl[version]] = registry(_.values)
      registry(_.keys).each(Names.shared.release(_))
      registry(_.clear())
      holders(_.clear())
      anonymous(_.clear())
      all

    closing.each(_.dispose())

  // Serializes a `Reply` to BinTEL body bytes; a valid reply always type-assigns, so this is total.
  private def encode(reply: Repl.Reply): Data = unsafely(reply.bintel)

  // Starts a server on `target` — a TCP port or a UNIX domain socket — with each accepted
  // connection an interactive session over its own current session. Returns a handle whose
  // `stop()` shuts the server down.
  //
  // Coaxial's `listen` is a scoped loan (`listen(lambda)(block)`) that closes the service when its
  // block returns, which does not fit this "bind now, return a stoppable handle, block elsewhere
  // on `awaitQuit`" shape. The `Bindable` instance underneath it does: it binds, accepts a
  // `Duplex` per connection, and stops — the same socket machinery the coaxial client connects
  // with, so the two ends cannot drift apart.
  // The evidence is taken as plain `using` parameters rather than through the `logs`/`raises`
  // sugar: a context-function result would introduce a fresh root capability of its own, which
  // could not then flow into `serve`'s.
  private def accept[target](target: target)(using bindable: target is Bindable)
    ( using Monitor, System, Probate, bindable.Input =:= Duplex )
    ( using (Compiler.Event is Loggable)^, Tactic[Bind.Error]^ )
  :   Socket.Service^ =

    val binding: bindable.Binding =
      safely(bindable.bind(target, Unset)).lest(Bind.Error(Bind.Error.Reason.PortInUse))

    @volatile var listening: Boolean = true

    val task = async:
      while listening do
        safely:
          val duplex: Duplex = summon[bindable.Input =:= Duplex](bindable.connect(binding))

          // Fire-and-forget: the fresh task handle is discarded (and the block yields `()`), so
          // the connection's capability is confined to this per-accept task and never leaks into
          // the enclosing accept loop's capture set.
          async:
            try converse(duplex) finally safely(duplex.close())

          ()

    // Vouched pure: the stop closure captures the accept task, whose capabilities outlive the
    // service (the caller `stop()`s it inside the same `supervise` scope).
    Sessions.vouchPure:
      Socket.Service: () =>
        listening = false
        safely(bindable.stop(binding))
        safely(task.await())
        ()

  def serve(port: Port over Tcp)(using Monitor, System, Probate)
  :   Socket.Service logs Compiler.Event raises Bind.Error =

    accept(port)

  def serve(socketPath: Text)(using Monitor, System, Probate)
  :   Socket.Service logs Compiler.Event raises Bind.Error =

    accept(Uds(socketPath))

  // One client's connection: its current session (created lazily, so a probe leaves none
  // behind), its context, and `respond`, which answers a request or, for an asynchronous
  // submission, pushes `Pending`, the streamed output and the final reply through `send` and
  // answers nothing. Both the socket loop and the web front-end drive one of these. A session
  // it starts is made as `rendering` and `developer` say.
  class Connection
    ( send:      Repl.Reply => Unit,
      rendering: Repl.Rendering = render,
      developer: Repl.Switches  = switches )
    ( using Monitor, System, Probate ):

    @volatile private var current: Optional[Text] = Unset

    // `send`, vouched pure: it is the socket's or the page's, and outlives every task that
    // pushes a reply through it (see `connection`), which a task could not otherwise hold.
    private val push: Repl.Reply -> Unit = caps.unsafe.unsafeAssumePure(send)

    // Guards `current`, `held` and `closed`: requests are answered concurrently, each on a task
    // of its own, and a connection must be counted once on each session it has been on.
    private val switching: Mutex = Mutex()
    @volatile private var closed: Boolean = false

    // Every session this connection has been on. It stays on them all until it ends, so that a
    // session started for it is still there to come back to after a `/session` elsewhere.
    private var held: List[Text] = Nil

    // Called under `switching`.
    private def visit(name: Text): Unit =
      if !held.has(name) then
        hold(name)
        held = name :: held

      current = name

    // A connection that has closed starts no session: a request of its that is still being
    // answered finds none, rather than leaving a new one behind.
    def currentName: Text = current.or:
      val started: Optional[Text] = switching:
        if closed || current.present then Unset else
          val name = create(rendering, developer)
          visit(name)
          name

      started.let(prime)
      current.or(t"")

    // Moves this connection to the session `name`.
    private def switch(name: Text): Unit = switching { if !closed then visit(name) }

    // Ends the connection: it leaves every session it has been on, and each of those that was
    // started for a connection which asked for none by name is closed, unless another connection
    // is still on it. The socket loop and the web front-end call this when the client has gone.
    def close(): Unit =
      val left: List[Text] = switching:
        if closed then Nil else
          closed = true
          val all: List[Text] = held
          held = Nil
          all

      left.each(release)

    private def prime(name: Text): Unit = if frontend then
      session(name).let(_.prime { (done, total) => push(Repl.Reply.Warming(0, done, total)) })

    def name: Optional[Text] = current

    @volatile private var context: Optional[(Text, List[Repl.Pair])] = Unset

    private def applyContext(): Unit = context.let: (directory, environment) =>
      current.let: name =>
        session(name).let: repl =>
          val variables: Map[Text, Text] =
            environment.map { pair => (pair.key, pair.value) }.to[Map]

          ReplContext.set(repl.session, ReplContext.Values(directory, variables))

    // Where what a submission pushes ahead of its reply (`Diagnosing`) and after it (its advice)
    // goes, if anywhere.
    private val pushes: Optional[Repl.Reply -> Unit] = if frontend then push else Unset

    def respond(request: Repl.Request): Optional[Repl.Reply] logs Compiler.Event = request match
      case Repl.Request.Tokenize(id, code) =>
        val scope: List[Repl.ScopeBinding] = session(currentName).lay(Nil)(_.scopeAt(code))

        Repl.Reply.Tokenized
          ( id,
            Repl.tokenize(code),
            Repl.incomplete(code),
            Repl.classify(code) == Repl.Verdict.Language,
            scope )

      case Repl.Request.Submit(id, code) =>
        val inactive: Repl.Reply.Failed =
          Repl.failed(id, FlameBolts(FlameBolts.core, 3), t"no active session")

        session(currentName).lay(inactive): repl =>
          if !repl.asyncEnabled then repl.react(id, code, onPush = pushes)
          else
            push(Repl.Reply.Pending(id))

            async:
              val output: Text => Unit = chunk =>
                Repl.streamChunks(chunk).each: (stream, text) =>
                  push(Repl.Reply.Output(id, text, stream))

              // `safely` catches only `Exception`s; an `Error` must not leave the entry pending.
              val reply: Repl.Reply =
                try
                  safely(repl.react(id, code, output, pushes)).or:
                    val bolt: fulminate.Bolt = FlameBolts(FlameBolts.core, 1, 3)
                    Repl.failed(id, bolt, t"the submission could not be processed")

                catch case error: Throwable =>
                  val bolt: fulminate.Bolt =
                    FlameBolts(FlameBolts.core, 1, 4).carrying(FlameBolts.of(error))

                  Repl.failed(id, bolt, error.toString.tt)

              push(reply)

            Unset

      case Repl.Request.Complete(id, code, offset) =>
        session(currentName).lay(Repl.Reply.Completed(id, Nil)): repl =>
          Repl.Reply.Completed(id, repl.completionsAt(code, offset))

      case Repl.Request.Session(id, name) =>
        val wasAbsent: Boolean = current.absent

        val opening: Sessions.Opening =
          if name != t"" then open(name, rendering, developer)
          else if wasAbsent then Sessions.Opening.Created
          else Sessions.Opening.Exists

        // A name which is another daemon's on this machine starts no session, and the
        // connection stays where it was: on no session, if it was on none.
        if opening == Sessions.Opening.Taken then
          Repl.Reply.Session(id, current.or(t""), names, Repl.SessionOutcome.Taken)
        else
          val created: Boolean = opening == Sessions.Opening.Created
          if name != t"" then switch(name)
          if created && name != t"" then prime(name)
          val outcome = if created then Repl.SessionOutcome.Created else Repl.SessionOutcome.Joined
          val reply = Repl.Reply.Session(id, currentName, names, outcome)
          applyContext()
          reply

      case Repl.Request.Join(id, name) =>
        if session(name).present then
          switch(name)
          applyContext()
          Repl.Reply.Session(id, name, names, Repl.SessionOutcome.Joined)
        else
          Repl.Reply.Session(id, current.or(t""), names, Repl.SessionOutcome.Missing)

      case Repl.Request.Create(id, name) =>
        open(name, rendering, developer) match
          case Sessions.Opening.Created =>
            switch(name)
            prime(name)
            applyContext()
            Repl.Reply.Session(id, name, names, Repl.SessionOutcome.Created)

          case Sessions.Opening.Exists =>
            Repl.Reply.Session(id, current.or(t""), names, Repl.SessionOutcome.Exists)

          case Sessions.Opening.Taken =>
            Repl.Reply.Session(id, current.or(t""), names, Repl.SessionOutcome.Taken)

      case Repl.Request.SessionList(id) =>
        Repl.Reply.SessionList(id, names)

      case Repl.Request.Context(_, directory, environment) =>
        context = (directory, environment)
        applyContext()
        Unset

      case Repl.Request.Quit(_) =>
        quit.offer(()) yet Unset

  // A connection holds its `send` and the monitor, both of which outlive it (they are the
  // socket's or the page's); vouched pure so it can be kept and called from anywhere.
  def connection
    ( send:      Repl.Reply => Unit,
      rendering: Repl.Rendering = render,
      developer: Repl.Switches  = switches )
    ( using Monitor, System, Probate )
  :   Connection =

    caps.unsafe.unsafeAssumePure(new Connection(send, rendering, developer))

  private def converse(duplex: Duplex)(using Monitor, System, Probate)
  :   Unit logs Compiler.Event =

    import strategies.throwUnsafely

    val writes: Mutex = Mutex()

    // The one writer, so a reply pushed at any time cannot interleave with another: `Duplex.send`
    // leaves serialization to its caller.
    def send(payload: Data): Unit =
      writes:
        try duplex.send(zephyrine.Stream(LengthPrefix.encode(payload)))
        catch case _: Throwable => ()

    val connection: Connection = this.connection: reply => send(encode(reply))

    try
      // One record per request, framed by its four-byte big-endian length. A framing or truncation
      // error (a client that vanished mid-record) raises, and the `catch` below ends the
      // conversation exactly as the end of the stream does.
      val requests = duplex.source.chunks.frames[LengthPrefix]

      requests.each: (message: Data) =>
        async:
          // Decoded before it is answered, so that a failure to answer carries the request's own
          // id: the client settles only the entries it has pending, and 0 is never one of them.
          val request: Optional[Repl.Request] = safely(Bintel.read[Repl.Request](message))

          val unparsed: Repl.Reply.Failed =
            Repl.failed(0, FlameBolts(FlameBolts.core, 4, 1), t"the request could not be parsed")

          val response: Optional[Repl.Reply] =
            request.lay(unparsed): request =>
              try connection.respond(request)
              catch case error: Throwable =>
                val bolt: fulminate.Bolt =
                  FlameBolts(FlameBolts.core, 4, 2).carrying(FlameBolts.of(error))

                Repl.failed(Repl.requestId(request), bolt, error.toString.tt)

          response.let: reply => send(encode(reply))
    catch case _: Throwable => ()
    finally connection.close()

    // Decodes one request and dispatches on the CURRENT session: `tokenize` is stateless (the
    // lexer); `submit`/`complete` run on `current`'s `Repl`; `session` switches/reports sessions;
    // `quit` stops the whole server (all sessions). `Unset` means no reply is sent.
