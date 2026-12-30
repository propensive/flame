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

import pyrocosm.{Actions, Block, Control, Event, Hints, Inline, Input, Interface, Language}
import pyrocosm.{Panel, Token, Tone, Tongue, hints}
import soundness.*
import soundness.dysasymptotics.linearSize
import soundness.sortingAlgorithms.timsort

// The REPL as a Pyrocosm interface: a transcript of submissions and their results, a prompt,
// and, for the web, the sessions to choose from. One of these per session, driven by an
// `Engine`, and shown by whichever frontend: the terminal commits its settled entries to the
// scrollback; the web scrolls. Nothing here names a key, a colour or a pixel.
object ReplInterface:
  // Which session to start in: the server's choice, an existing one, or a new one.
  enum Session:
    case Default
    case Join(name: Text)
    case Create(name: Text)

  // `navigation` puts a panel of sessions beside the transcript (the web); `quitAllowed` lets
  // `/quit` stop the server (not from a page); `context` is the working directory and
  // environment; `commands` are submitted first (`/set …`, `/language …`, `/classload …`);
  // `history` holds the earlier submissions, oldest first; `persist` is given a submission worth
  // remembering; and `leave` is called on `/quit` and `/disconnect`, when the frontend should
  // stop. `help` gives a line of documentation for each of some qualified names, and `pages`
  // the URL of the page documenting each, for a front-end in which a name can be a link: a
  // reply's names which have a page link to it. `locale` is the language Flame's own words are
  // said in: a page's reader's; English at a terminal.
  case class Options
    ( title:        Text                              = t"Flame",
      navigation:   Boolean                           = false,
      quitAllowed:  Boolean                           = true,
      session:      Session                           = Session.Default,
      context:      Optional[(Text, List[Repl.Pair])] = Unset,
      commands:     List[Text]                        = Nil,
      history:      List[Text]                        = Nil,
      historyLimit: Int                               = 100,
      persist:      Text => Unit                      = _ => (),
      leave:        () => Unit                        = () => (),
      help:         List[Text] -> Map[Text, Text]     = _ => Map(),
      pages:        List[Text] -> Map[Text, Text]     = _ => Map(),
      locale:       Locale[Tongue.Chrome]             = Tongue.english )

  // The delay before a completion is asked for after a keystroke, so typing is not a query
  // per character.
  private val ghostDelay: Long = 200L

  private def muted(text: Text): Inline = Inline.Toned(Tone.Muted, Inline.text(text))

  // The marker before the user's text: the Powerline triangle (U+E0B0), in the accent tone while
  // the line reads as Scala, and in the info tone once it reads as natural language.
  private def prompt(prose: Boolean): List[Inline] =
    List(Inline.Toned(if prose then Tone.Info else Tone.Accent, Inline.text(t"\ue0b0 ")))

  // The columns the marker takes: a completed line is echoed past them, so it does not move.
  private def promptWidth: Int = Inline.plain(prompt(false)).length

  private def lastBreak(text: Text): Optional[Ordinal] = text.pinpoint(_ == '\n', bidi = Rtl)

  private def blankLastLine(text: Text): Boolean =
    lastBreak(text).lay(false): newline => text.skip(newline.n0 + 1).blank

  private def stripTrailingBlank(text: Text): Text =
    if !blankLastLine(text) then text
    else lastBreak(text).lay(text): newline => text.keep(newline.n0)

  // A character that may continue an identifier.
  private def identifying(char: Char): Boolean = char.alphanumeric || char == '_'

  // A notice of the compiler's text, with its ANSI styling removed.
  private def plainNotice(tone: Tone, text: Text): Block =
    Block.Notice(tone, Unset, List(Block.paragraph(SemanticRender.stripAnsi(text))))

class ReplInterface(engine: Engine, options: ReplInterface.Options)(using Monitor, Probate):
  import ReplInterface.*

  private given locale: Locale[Tongue.Chrome] = options.locale

  val transcript: pyrocosm.Live[Sequence[Block]] = pyrocosm.Live(Sequence())
  val sessions:   pyrocosm.Live[Sequence[Block]] = pyrocosm.Live(Sequence())

  // What stands above the prompt, outside its frame: the server's warm-up, while it lasts (see
  // `Repl#prime`). Not in the transcript, whose settled entries the terminal commits to the
  // scrollback.
  val status: pyrocosm.Live[Sequence[Block]] = pyrocosm.Live(Sequence())

  val field: Control.Field =
    Control.Field
      ( Input(t"repl"), Control.Field.Kind.Code(Language.Scala),
        decoration = pyrocosm.Live(Control.Field.Decoration(prompt = prompt(false))),
        notification = Control.Field.Notify.Keystrokes,
        history = pyrocosm.Live(options.history.to[Sequence]) )

  val interface: Interface =
    val navigation: List[Panel] =
      if !options.navigation then Nil
      else
        val panel: Panel =
          Panel
            ( Panel.Id(t"sessions"),
              Panel.Role.Navigation,
              Inline.text(Phrases.sessions()),
              sessions,
              Panel.Priority.Important )

        List(panel)

    val transcriptPanel: Panel =
      Panel
        ( Panel.Id(t"transcript"),
          Panel.Role.Transcript,
          Unset,
          transcript,
          Panel.Priority.Essential,
          hints = Hints(hints.Follow, hints.terminal.Border.None) )

    val statusPanel: Panel =
      Panel
        ( Panel.Id(t"status"),
          Panel.Role.Prompt,
          Unset,
          status,
          Panel.Priority.Essential,
          hints = Hints(hints.terminal.Border.None) )

    val promptPanel: Panel =
      Panel
        ( Panel.Id(t"prompt"),
          Panel.Role.Prompt,
          Unset,
          pyrocosm.Live(Sequence()),
          Panel.Priority.Essential,
          controls = List(field),
          hints = Hints(hints.terminal.Border.Rules) )

    val main: List[Panel] = List(transcriptPanel, statusPanel, promptPanel)

    Interface
      ( Inline.text(options.title),
        navigation + main,
        hints = Hints(hints.terminal.Occupancy.Inline) )

  // The entries whose reply is still to come, by request id, with the output streamed so far.
  // Tables written in place, each behind a lock of its own: a reader sees an entry or does not,
  // never a half-built one, and an entry is added or removed without the rest being copied.
  // They are read and written only under `lock`, below, and each is entered for one operation
  // at a time, so none is ever entered from inside another's block, or its own.
  private val pending: Registry.Shared[Int, Block] = Registry.Shared()
  private val codes:   Registry.Shared[Int, Block] = Registry.Shared()

  // Where in the transcript each of those entries was put: an entry is appended, and replaced
  // where it is each time it changes, so its place holds for as long as nothing is removed
  // from the transcript before it. `/clear` is all that removes anything, and forgets every
  // place as it does; `install` checks the place regardless, and looks for the entry if it is
  // not there.
  private val places: Registry.Shared[Int, Int] = Registry.Shared()

  // What each has printed so far, the newest chunk first: a line that prints is pushed a chunk
  // at a time, and a chunk put at the front is not one for which those before it are copied.
  private val outputs: Registry.Shared[Int, List[Block]] = Registry.Shared()

  // The entries whose rejection is to be followed by advice on a missing given (see
  // `Repl#react`): each stays pending, showing its rejection, until the advice settles it.
  private val advising: Atomic.Ref[List[Int]] = Atomic.Ref(Nil)

  // The entries known to have failed (a `Diagnosing` push) whose diagnostics are still to come:
  // each keeps its gauge, captioned to say so, until the rejection settles it.
  private val diagnosing: Atomic.Ref[List[Int]] = Atomic.Ref(Nil)

  // The sessions offered for selection: the action of each, by its name.
  private val choices: Actions.Keyed[Text] = Actions.Keyed: (name: Text) => name

  // Serializes every mutation of the interface — a keystroke, a reply arriving on the engine's
  // strand, a startup command's continuation — so the transcript and the field are updated by one
  // strand at a time.
  private val lock: Mutex = Mutex()

  // Why the session could not start, if it could not: the driver turns it into an exit status.
  @volatile var failure: Optional[Text] = Unset

  // The version of the field's text as the front-end last reported it: the front-end numbers
  // its edits (see Pyrocosm's `Control.Field`), a decoration says which version it describes,
  // and a reply the engine computed for an older version is dropped when it arrives.
  @volatile private var version: Int = 0
  @volatile private var language: Boolean = false

  // The text the field's completions were asked for: they stay while the user types on into
  // the same identifier, and go the moment the text changes otherwise.
  @volatile private var completedFor: Text = t""

  // The scope row as the server last reported it. It stays beneath the text while a keystroke's
  // own report is awaited, rather than vanishing and reappearing with every key.
  @volatile private var scopeRow: List[Block] = Nil
  private var count: Int = 0

  engine.pushed: reply => lock(pushed(reply))

  // ── Startup ────────────────────────────────────────────────────────────────────────────

  def start(): Unit = lock:
    val open: Int => Repl.Request = options.session match
      case Session.Default      => Repl.Request.Session(_, t"")
      case Session.Join(name)   => Repl.Request.Join(_, name)
      case Session.Create(name) => Repl.Request.Create(_, name)

    // The name which was asked for, which is what a refusal is about: the reply's own is the
    // session the connection is on, and it is on none.
    def asked(name: Text): Text = options.session match
      case Session.Default        => name
      case Session.Join(chosen)   => chosen
      case Session.Create(chosen) => chosen

    engine.request(open): reply =>
      lock:
        reply match
          case Repl.Reply.Session(_, name, names, outcome) =>
            outcome match
              case Repl.SessionOutcome.Missing =>
                refuse(FlameBolts(FlameBolts.core, 2, 1), Repl.messages.noSession(name))

              case Repl.SessionOutcome.Exists =>
                refuse(FlameBolts(FlameBolts.core, 2, 2), Repl.messages.sessionExists(name))

              case Repl.SessionOutcome.Taken =>
                refuse(FlameBolts(FlameBolts.core, 2, 3), Repl.messages.nameTaken(asked(name)))

              case Repl.SessionOutcome.Created =>
                note(Repl.messages.started(name))
                listSessions(names, name)
                begin()

              case _ =>
                note(Repl.messages.session(name))
                listSessions(names, name)
                begin()

          case _ =>
            notice(Tone.Failure, Phrases.noResponse())

  // The context, then the startup commands one after another, each awaited so its effect
  // (`/set experimental` before a feature) precedes the next.
  private def begin(): Unit =
    options.context.let: (directory, environment) =>
      engine.send(Repl.Request.Context(_, directory, environment))

    def run(commands: List[Text]): Unit = commands match
      case Nil             => ()
      case command :: rest => submit(command, () => lock(run(rest)))
      case _               => ()

    run(options.commands)

  // ── The transcript ─────────────────────────────────────────────────────────────────────

  private def append(block: Block): Unit = transcript.append(block)

  // `/clear`: nothing is left in the transcript, so no awaited entry has a place in it. Each is
  // still awaited, and its reply still settles it, but it is no longer shown.
  private def clear(): Unit =
    transcript() = Sequence()
    places(_.clear())

  private def note(text: Text): Unit = append(Block.Paragraph(List(muted(text))))

  private def notice(tone: Tone, text: Text): Unit =
    append(Block.Notice(tone, Unset, List(Block.paragraph(text))))

  // The session could not be opened as asked: the reason, after its bolt code's label, is shown
  // and kept as the `failure` the driver exits on, and the front-end is left.
  private def refuse(bolt: fulminate.Bolt, message: Text): Unit =
    val labelled: Text = t"${bolt.label} $message"
    failure = labelled
    notice(Tone.Failure, labelled)
    options.leave()

  // An entry keeps the frame its line was entered at: a rule above and below the code. What
  // the code printed is inside the frame, directly after the code, since that is how the model
  // says whose output it is: the web draws it as the lower part of the code's own block, with
  // no gutter. Only the output the content begins with is the code's in that sense; whatever
  // comes after anything else (a message of the engine's, the result) follows the frame.
  private def framed(code: Block, content: List[Block]): List[Block] =
    def printed(todo: List[Block], done: List[Block]): (List[Block], List[Block]) = todo match
      case (output: Block.Output) :: tail => printed(tail, output :: done)
      case _                              => (done.reverse, todo)

    val (output, rest) = printed(content, Nil)
    List(Block.Rule(Block.Side.Above), code) + output + List(Block.Rule(Block.Side.Below)) + rest

  // The submitted line of the entry `id`, as it was last highlighted.
  private def shown(id: Int): Block = codes(_.probe(id, Unset)).or(Block.Code(Language.Scala, Nil))

  // The entry `id` while its reply is awaited: `code` within its frame, with what the line has
  // printed so far, and a gauge after it. This is `framed(code, printed + List(gauge))`, built
  // in one pass from the newest chunk back: it is made again for every chunk that arrives.
  private def awaiting(id: Int, code: Block): Block =
    val caption: List[Inline] =
      if !diagnosing().has(id) then Inline.text(Phrases.evaluating())
      else List(Inline.Toned(Tone.Failure, Inline.text(Phrases.diagnosing())))

    val gauge: Block = Block.Gauge(pyrocosm.Status.Indeterminate(), caption)
    var content: List[Block] = List(Block.Rule(Block.Side.Below), gauge)
    outputs(_.probe(id, Nil)).each { (output: Block) => content = output :: content }
    Block.Group(Block.Rule(Block.Side.Above) :: code :: content)

  private def entry(id: Int): Block = awaiting(id, shown(id))

  // `blocks` as they are shown: the names in them which have a page of documentation link to it.
  private def linked(block: Block): Block =
    Links.resolve(List(block), options.pages).head.or(block)

  // Puts `settled` in the transcript in place of the entry `id`, if it is still awaited.
  // It is replaced where `submit` put it, the other entries being shared and not copied: a line
  // which prints is shown again for every chunk, however long the transcript. Should the entry
  // not be where it was put, it is looked for, and an entry `/clear` has removed is not found.
  private def install(id: Int, settled: Block): Unit =
    pending(_.probe(id, Unset)).let: current =>
      transcript.amend: entries =>
        def here(place: Ordinal): Boolean = entries.at(place).lay(false)(_ eq current)

        val recorded: Optional[Ordinal] =
          places(_.probe(id, Unset)).let(Ordinal.zerary(_)).let: place =>
            if here(place) then place else Unset

        val place: Optional[Ordinal] = recorded.or(entries.where(_ eq current))
        place.let { place => places(_.put(id, place.n0)) }
        place.lay(entries)(entries.define(_, settled))

      pending(_.put(id, settled))

  private def replace(id: Int, block: Block): Unit = install(id, linked(block))

  // The entry `id`, still awaited, shown again: it has printed more, or is being diagnosed.
  // Only its code can name anything with a page, so only its code is searched for such names,
  // and not everything it has printed, which `replace(id, entry(id))` would search each time.
  private def refresh(id: Int): Unit =
    if pending(_.holds(id)) then install(id, awaiting(id, linked(shown(id))))

  // The reply carries the whole of the run's output itself, so the chunks streamed while it
  // ran are not kept alongside it.
  private def settle(id: Int, blocks: List[Block]): Unit =
    replace(id, Block.Group(framed(shown(id), blocks)))
    pending(_.discard(id))
    places(_.discard(id))
    outputs(_.discard(id))
    codes(_.discard(id))
    diagnosing.revise(_.filter(_ != id))

  // A reply's content as blocks: those it carries, or, from a server rendering text, its text.
  private def content(reply: Repl.Reply): List[Block] = reply match
    case Repl.Reply.Ran(_, value, output, tpe, name, diagnostics, _, spans, blocks) =>
      if blocks != t"" then Blocks.decode(blocks)
      else
        val shown: List[Inline] = value.lay(Nil: List[Inline]): (value: Text) =>
          Inline.text(SemanticRender.stripAnsi(value))

        val phrase: Optional[Inline] = if shown.nil then Unset else Inline.Phrase(shown)

        val result: List[Block] =
          if shown.nil && tpe.absent then Nil else Blocks.result(name, phrase, tpe)

        val warnings: List[Block] =
          if diagnostics == t"" then Nil else List(plainNotice(Tone.Warning, diagnostics))

        Blocks.output(output, spans, ansi = false) + result + warnings

    case Repl.Reply.Rejected(_, diagnostics, _, blocks) =>
      if blocks != t"" then Blocks.decode(blocks) else List(plainNotice(Tone.Failure, diagnostics))

    case Repl.Reply.Advised(_, diagnostics, _, blocks) =>
      if blocks != t"" then Blocks.decode(blocks) else List(plainNotice(Tone.Failure, diagnostics))

    case Repl.Reply.Threw(_, output, diagnostics, _, spans, blocks) =>
      if blocks != t"" then Blocks.decode(blocks)
      else
        val failure: List[Block] = List(plainNotice(Tone.Failure, diagnostics))
        Blocks.output(output, spans, ansi = false) + failure

    case Repl.Reply.Crashed(_, diagnostics, _, blocks) =>
      if blocks != t"" then Blocks.decode(blocks) else List(plainNotice(Tone.Failure, diagnostics))

    case Repl.Reply.Failed(_, message) =>
      List(Block.Notice(Tone.Failure, Unset, List(Block.paragraph(message))))

    case _ =>
      Nil

  // The submitted line, highlighted as the reply reports it (with its error spans), else as
  // the lexer alone sees it.
  private def code(text: Text, reply: Optional[Repl.Reply]): Block =
    val highlight: List[Repl.Token] = reply match
      case Repl.Reply.Ran(_, _, _, _, _, _, highlight, _, _) => highlight
      case Repl.Reply.Rejected(_, _, highlight, _)           => highlight
      case Repl.Reply.Threw(_, _, _, highlight, _, _)        => highlight
      case Repl.Reply.Crashed(_, _, highlight, _)            => highlight
      case _                                                 => tokens(text)

    Blocks.indented(Blocks.code(highlight), promptWidth)

  private def tokens(text: Text): List[Repl.Token] =
    if text.starts(t"/") then Blocks.command(text) else Repl.tokenize(text)

  // A submission: a pending entry, the request, and the entry settled by the reply. The entry
  // is made as the request is, once its id is known and before it is sent: an in-process
  // engine answers before `request` returns. `done` runs once the reply is in, for the startup
  // commands' sequencing.
  private def submit(text: Text, done: () => Unit = () => ()): Unit =
    val build: Int => Repl.Request = (id: Int) =>
      val line: Block = code(text, Unset)
      codes(_.put(id, line))
      val block = entry(id)
      pending(_.put(id, block))
      places(_.put(id, transcript().size))
      append(block)
      Repl.Request.Submit(id, text)

    engine.request(build): reply =>
      lock:
        reply match
          case Repl.Reply.Pending(_) => () // the fill comes later, pushed

          case other =>
            val id = Repl.replyId(other)
            val line: Block = code(text, other)
            codes(_.put(id, line))

            // A rejection with advice to come keeps its entry pending, under a gauge: an entry
            // that has settled is history, which the terminal has put beyond amending.
            if advising().has(id) then
              val seeking: Block =
                Block.Gauge(pyrocosm.Status.Indeterminate(), Inline.text(Phrases.seekingAdvice()))

              replace(id, Block.Group(framed(shown(id), content(other) + List(seeking))))
            else
              settle(id, content(other))

            done()

  private def pushed(reply: Repl.Reply): Unit = reply match
    case Repl.Reply.Output(id, chunk, stream) =>
      // A chunk for an entry which has settled has nowhere to be shown, and is not kept.
      if pending(_.holds(id)) then
        val block: Block = Block.Output(chunk, error = stream == Repl.stderrStream)
        outputs { outputs => outputs.put(id, block :: outputs.probe(id, Nil)) }
        refresh(id)

    case Repl.Reply.Pending(_) => ()

    case Repl.Reply.Diagnosing(id) =>
      if pending(_.holds(id)) then
        diagnosing.revise(id :: _)
        refresh(id)

    case Repl.Reply.Advising(id) =>
      advising.revise(id :: _)

    case Repl.Reply.Advised(id, _, _, _) =>
      advising.revise(_.filter(_ != id))
      if pending(_.holds(id)) then settle(id, content(reply))

    case Repl.Reply.Warming(_, done, total) =>
      if done >= total then status.amend(_ => Sequence())
      else
        val gauge: Block =
          Block.Gauge
            ( pyrocosm.Status.Fraction(done.toDouble/total), Inline.text(Phrases.warmingUp()) )

        status.amend(_ => Sequence(gauge))

    case other =>
      val id = Repl.replyId(other)
      if pending(_.holds(id)) then settle(id, content(other))

  // ── Sessions ───────────────────────────────────────────────────────────────────────────

  private def listSessions(names: List[Text], current: Text): Unit =
    if options.navigation then
      val items: List[Block.Item] = names.map: (name: Text) =>
        // The action for a session is made once and kept (`choices`), so a redrawn listing
        // offers the same action object the event will name; the current session is the
        // chosen one, which each front-end marks in its own way.
        Block.Item(List(Block.paragraph(name)), choices(name), selected = name == current)

      sessions() = if items.nil then Sequence() else Sequence(Block.Listing(false, items))

  private def switchTo(name: Text): Unit =
    engine.request(Repl.Request.Session(_, name)): reply =>
      lock:
        reply match
          case Repl.Reply.Session(_, current, names, outcome) =>
            if name == t"" then note(Repl.messages.sessionList(current, names))
            else if outcome == Repl.SessionOutcome.Taken then
              val bolt: fulminate.Bolt = FlameBolts(FlameBolts.core, 2, 3)
              notice(Tone.Failure, t"${bolt.label} ${Repl.messages.nameTaken(name)}")
            else if outcome == Repl.SessionOutcome.Created then note(Repl.messages.started(current))
            else note(Repl.messages.switched(current))

            listSessions(names, current)

          case _ =>
            notice(Tone.Failure, Phrases.noResponse())

  // ── The prompt ─────────────────────────────────────────────────────────────────────────

  private def naturalLanguage(text: Text): Boolean =
    !text.starts(t"/") && !text.starts(t" ") && !text.starts(t"\t") && text.trim != t"" &&
      Repl.classify(text) == Repl.Verdict.Language

  private def decorate(text: Text, caret: Int, current: Int): Unit =
    version = current
    val command = text.starts(t"/")
    val prose = !command && naturalLanguage(text)
    language = prose
    val multiline = text.contains(t"\n")

    val incomplete =
      !command && !prose && (Repl.incomplete(text) || (multiline && !blankLastLine(text)))

    val hint: Text = Phrases.proseHint()
    val detail: List[Block] = if prose then List(Block.Paragraph(List(muted(hint)))) else Nil

    if text == t"" then scopeRow = Nil

    val extending: Boolean =
      caret == text.length && text.starts(completedFor) &&
        text.skip(completedFor.length).all(identifying)

    val kept: List[Control.Field.Completion] =
      if extending then field.decoration().completions else Nil

    // A string still being typed is a string to the end of its line, not what the scanner
    // recovers from its missing quote with.
    field.decoration() =
      Control.Field.Decoration
        ( Token.closeStrings(tokens(text).map(Blocks.token)), kept, incomplete, detail + scopeRow,
          prompt = prompt(prose), version = current )

    if text != t"" then
      engine.request(Repl.Request.Tokenize(_, text)): reply =>
        lock:
          reply match
            case Repl.Reply.Tokenized(_, _, _, _, scope) if version == current =>
              val row: List[Block] =
                if scope.nil then Nil
                else
                  // The scope as a context function: each wrapper's contextual values (outermost
                  // first, parenthesised when there are several) before its own `?=>`, so nested
                  // blocks read `outer ?=> inner ?=>`; the named bindings on a line beneath.
                  val contextual: List[Repl.ScopeBinding] = scope.filter(_.contextual)
                  val named: List[Repl.ScopeBinding] = scope.filter(!_.contextual).order(-_.level)

                  // The parts joined by `, ` tokens: the first stands alone, each later one is
                  // preceded by the separator it follows.
                  def commas(parts: List[List[Token]]): List[Token] =
                    val separated: List[List[Token]] = parts.indexed.map: (part, ordinal) =>
                      if ordinal == Prim then part else Token(t", ", Token.Accent.Symbol) :: part

                    separated.flat

                  val context: List[Token] =
                    val clauses: List[List[Token]] =
                      contextual.group(_.level).to[List].order(-_(0)).indexed
                      . map: (entry, ordinal) =>
                        val (_, group) = entry

                        val types: List[Token] = commas:
                          group.map: binding => List(Token(binding.tpe, Token.Accent.Typal))

                        val open: Token = Token(t"(", Token.Accent.Parens)
                        val close: Token = Token(t")", Token.Accent.Parens)

                        val grouped: List[Token] =
                          if group.size > 1 then (open :: types) + List(close) else types

                        val separator: List[Token] =
                          if ordinal == Prim then Nil else List(Token(t" ", Token.Accent.Unparsed))

                        (separator + grouped) + List(Token(t" ?=>", Token.Accent.Symbol))

                    clauses.flat

                  val values: List[Token] = commas:
                    named.map: binding =>
                      List
                        ( Token(binding.name.or(t"_"), Token.Accent.Term, Token.Role.Binding),
                          Token(t": ", Token.Accent.Symbol),
                          Token(binding.tpe, Token.Accent.Typal) )

                  // Two lines of one paragraph: the contextual values, then the named ones.
                  val contextLine: List[List[Token]] = if context.nil then Nil else List(context)
                  val valuesLine:  List[List[Token]] = if values.nil then Nil else List(values)
                  val lines: List[List[Token]] = contextLine + valuesLine

                  val content: List[Inline] =
                    val pieces: List[List[Inline]] = lines.indexed.map: (tokens, ordinal) =>
                      val snippet: Inline = Inline.Snippet(Language.Scala, tokens)
                      if ordinal == Prim then List(snippet) else List(Inline.Break(), snippet)

                    pieces.flat

                  List(Block.Paragraph(content))

              scopeRow = row
              field.decoration.amend(_.copy(detail = detail + row))

            case _ => ()

      // Completions, a moment after the last keystroke, when the caret ends an identifier.
      if !prose && caret == text.length && (text.last.lay(false)(identifying) || text.ends(t"/"))
      then
        async:
          snooze(ghostDelay.toDouble*Milli(Second))
          if version == current then complete(text, caret, current, apply = false)

  private def whole(name: Text): Boolean = name.starts(t"/")

  // Ask for completions; `apply` puts a lone candidate straight into the text (a Tab), while
  // several become the field's list either way.
  private def complete(text: Text, caret: Int, current: Int, apply: Boolean): Unit =
    engine.request(Repl.Request.Complete(_, text, caret)): reply =>
      lock:
        reply match
          case Repl.Reply.Completed(_, items) if version == current =>
            // A lone candidate on a Tab goes straight into the text; otherwise the candidates
            // become the field's completion list.
            val lone: Optional[Repl.CompletionItem] =
              if apply && items.size == 1 then items.head else Unset

            lone.let: single =>
              val name = single.name

              val replaced: Text =
                if whole(name) then name
                else
                  var start = caret

                  while start > 0 && text.at(Ordinal.zerary(start - 1)).lay(false)(identifying)
                  do start -= 1

                  t"${text.keep(start)}$name${text.skip(caret)}"

              // Proposed to the front-end, which owns the text: taken if nothing has been typed
              // since, and reported back as the next edit, which decorates it.
              field.revise(current, replaced, replaced.length)

            if lone.absent then
              // A candidate with a qualified name may have a line of documentation to hand,
              // from `options.help`: a local lookup, never a query, and one for the whole list.
              val infos: Map[Text, Text] = options.help(items.bind(_.qualified.lay(Nil)(List(_))))

              val completions: List[Control.Field.Completion] =
                items.map: (item: Repl.CompletionItem) =>
                  Control.Field.Completion
                    ( item.name,
                      item.kind,
                      item.signature,
                      whole(item.name),
                      info = item.qualified.let(infos.at(_)) )

              completedFor = text
              field.decoration.amend(_.copy(completions = completions))

          case _ => ()

  // A command flame does not know, echoed past the marker, with the refusal beneath it.
  private def unknownCommand(text: Text): Block =
    val echo: Block = Blocks.indented(Blocks.code(Blocks.command(text)), promptWidth)
    val refusal: Text = Repl.messages.unknownCommand(text)
    Block.Group(List(echo, Block.Notice(Tone.Warning, Unset, List(Block.paragraph(refusal)))))

  // A line that reads as natural language, echoed past the marker, with the explanation beneath.
  private def naturalLanguageEntry(text: Text): Block =
    val echo: Block = Block.paragraph(t"${t" "*promptWidth}$text")

    val explanation: Text = Phrases.proseUnanswered()
    Block.Group(List(echo, Block.Paragraph(List(muted(explanation)))))

  // The field's history is Pyrocosm's, with the oldest first and no more than
  // `options.historyLimit` in it.
  private def remember(text: Text): Unit =
    field.history.amend: history => (history :+ text).keep(options.historyLimit, Rtl)
    options.persist(text)

  def handle(event: Event): Unit = lock:
    event match
      case Event.Edited(_, text, caret, edition) => decorate(text, caret, edition)

      case Event.Key(Keypress.Tab) =>
        val text = field.value()
        if !language && text != t"" then complete(text, text.length, version, apply = true)

      case Event.Key(_) => ()

      case Event.Submitted(_, submitted) =>
        val text = stripTrailingBlank(submitted)
        scopeRow = Nil
        field.decoration() = Control.Field.Decoration(prompt = prompt(false), version = version)

        if text.trim != t"" then
          if field.history().last != text then remember(text)

          if text == t"/clear" then clear()
          else if text == t"/disconnect" then options.leave()
          else if text == t"/quit" then
            if options.quitAllowed then
              engine.send(Repl.Request.Quit(_))
              options.leave()
            else
              note(Phrases.cannotStop())
          else if text == t"/session" || text.starts(t"/session ") then
            switchTo(text.chomp(t"/session").trim)
          else if text.starts(t"/") && !Repl.isCommand(text) then
            append(unknownCommand(text))
          else if naturalLanguage(text) then
            append(naturalLanguageEntry(text))
          else
            submit(text)

      case Event.Pressed(action) =>
        choices.key(action).let: (name: Text) => switchTo(name)

      case Event.Closed => engine.close()
      case _            => ()
