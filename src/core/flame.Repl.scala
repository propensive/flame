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
import java.lang as jl
import java.net as jn
import java.util.concurrent as juc

// With `scala` out of `-Yimports` (Soundness #1693), the prelude's collections are proscenium's
// opaque `List`/`Set`/`Map`. `compat` restores the stdlib-shaped operations on them, and `sci`
// names the stdlib collections the Dotty compiler API — which flame drives directly — speaks
// throughout.
import scala.caps
import scala.collection.immutable as sci
import scala.quoted.*

// Dotty parser internals, used (aliased, to avoid clashing with Soundness names) only to
// probe a line syntactically — whether it is an incomplete prefix (`Repl.incomplete`) and
// whether/where it stops parsing as Scala at all (`Repl.classify`).
import dotty.tools.dotc.core.Contexts as DottyContexts
import dotty.tools.dotc.interfaces as DottyInterfaces
import dotty.tools.dotc.parsing.Parsers as DottyParsers
import dotty.tools.dotc.reporting.StoreReporter as DottyStoreReporter
import dotty.tools.dotc.util.SourceFile as DottySourceFile

import ambience.*
import anthology.*
import anthology.Compiler.Notice
import anticipation.*
import aperture.*
import contingency.*
import denominative.*
import digression.*
import distillate.*
import eucalyptus.*
import galilei.*
import gossamer.*
import harlequin.*
import hellenism.*
import hieroglyph.*
import inimitable.*
import murmuration.to
import parasite.*
import prepositional.*
// Named imports only: a wildcard would make `Text is Tel.Decodable` ambiguous with the anchor
// above.
import pyrocosm.Block
import pyrocosm.Diversions
import rudiments.*
import symbolism.*
import proscenium.dysasymptotics.linearSize
import rudiments.sortingAlgorithms.timsort
import serpentine.*
import stratiform.*
import vacuous.*

import filesystemBackends.javaBaseFilesystem
import pathInterfaces.pathOnLinux
import stenography.Syntax

object Repl:
  object Layout:
    class Standard() extends Layout:
      def objectName(index: Int): Text = t"rs$$line$$$index"

      // Where the user's text sits in the wrapped source (see `wrap`): the file-scope imports,
      // the `object` header line, then the history imports precede it, and every line of it is
      // indented by two columns. `compile` uses these to map diagnostics back to the user's line.
      def bodyLine(history: List[Text], imports: List[Text]): Int = imports.size + 1 + history.size
      def indent: Int = 2

      def wrap(index: Int, history: List[Text], imports: List[Text], code: Text): Text =
        // The lambda parameters are annotated: `map` now goes through murmuration's `Mappable`,
        // whose element type is not yet fixed when gossamer's interpolator macro runs — leaving it
        // to inference crashes the macro's implicit search (`wildApprox` assertion).
        val historyImports = history.map: (statement: Text) => t"  $statement"
        val body = code.lines.map: (line: Text) => t"  $line"

        // The re-injected imports go at file scope — outside the wrapper object — so the
        // object's history imports, which carry the user's prior definitions, sit in an
        // inner scope and take precedence, just as a definition outranks a wildcard import.
        // (Otherwise a prior `val z` and a wildcard `import …*` that also binds `z` would
        // be two same-scope wildcard imports, and any use of `z` would be ambiguous.)
        val wrapper = t"object ${objectName(index)}:" :: (historyImports + body)
        (imports + wrapper).join(t"\n")

  trait Layout:
    def objectName(index: Int): Text
    def bodyLine(history: List[Text], imports: List[Text]): Int
    def indent: Int

    // `history` holds fully-rendered import statements (one per prior wrapper object), not
    // object names: the session renders them itself so it can exclude shadowed members.
    def wrap(index: Int, history: List[Text], imports: List[Text], code: Text): Text

  enum Outcome:
    // `name`/`tpe` are set only for a value-producing expression: the binding name chosen for
    // its result (shown, and usable on later lines) and its rendered type.
    case Ran(notices: List[Notice], value: Optional[Text], output: Text,
             name: Optional[Text] = Unset, tpe: Optional[TypeText] = Unset)

    case Threw(notices: List[Notice], error: Throwable, output: Text)
    case Rejected(notices: List[Notice])
    case Crashed(notices: List[Notice], error: StackTrace)

  // Captured stdout and stderr are kept IN ORDER, as they interleaved, and travel through an
  // `Outcome`'s `output` tagged in-band: each captured run is bracketed by a private-use marker
  // (`stdoutStart`/`stderrStart` … `streamEnd`), while text the engine itself produced (a command's
  // message, an import confirmation) carries none. `segments` strips the markers and yields the
  // plain text with each run's `OutputSpan`, which is what crosses the wire (`Reply.Ran.spans`) so
  // a front-end can shade stdout and stderr differently and leave the rest on the normal
  // background. In-band tagging keeps `Outcome` unchanged, and survives the engine appending to or
  // replacing `output` (a replaced output simply has no markers). The markers are private-use code
  // points that no program prints in practice; a stray one is dropped rather than shown.
  val stdoutStart: Char = '\uE000'
  val stderrStart: Char = '\uE001'
  val streamEnd:   Char = '\uE002'

  // A run of captured `stream` output (`out` or `err`) within a reply's plain `output`, by offset.
  case class OutputSpan(stream: Text, start: Int, length: Int)

  val stdoutStream: Text = t"out"
  val stderrStream: Text = t"err"

  // Wraps `text` as a tagged run of `stream` (see above).
  def tagged(stream: Text, text: Text): Text =
    val marker: Char = if stream == stderrStream then stderrStart else stdoutStart
    t"${marker.toString.tt}$text${streamEnd.toString.tt}"

  // The plain text of a tagged `output`, with the spans of its captured runs.
  def segments(tagged: Text): (Text, List[OutputSpan]) =
    val plain: StringBuilder = StringBuilder()
    var spans: List[OutputSpan] = Nil
    var open: Optional[(Text, Int)] = Unset

    tagged.each: char =>
      if char == stdoutStart || char == stderrStart then
        open = ((if char == stderrStart then stderrStream else stdoutStream), plain.length)
      else if char == streamEnd then
        open.let: (stream, start) =>
          if plain.length > start
          then spans = OutputSpan(stream, start, plain.length - start) :: spans

        open = Unset
      else
        plain.append(char)

    (plain.toString.tt, spans.reverse)

  // The captured runs of a tagged `output` as (stream, text) pairs — for streaming a chunk.
  def streamChunks(tagged: Text): List[(Text, Text)] =
    val (plain, spans) = segments(tagged)
    spans.map: span => (span.stream, plain.segment(span.start.z till (span.start + span.length).z))

  given outputSpanDecodable: OutputSpan is Tel.Decodable =
    import strategies.throwUnsafely
    Tel.DecodableDerivation.derived[OutputSpan]

  // One syntax-highlighting token of the submitted line. `accent` is the lowercased Harlequin
  // accent (a COLOUR category — `keyword`, `term`, `typal`, …); `role` is `binding`/`usage` for
  // a term or type (a styling policy may e.g. italicise bindings); `tpe` is the token's
  // fully-qualified Scala type, where the typechecker resolved one. ANSI/CSS rendering is the
  // front-end's concern.
  // `mark` flags a token that lies inside a diagnostic's span — `error` or `warning` — so the
  // front-end can underline the offending range in the submitted line (see `mark`).
  case class Token(text: Text, accent: Text, tpe: Optional[Text], role: Optional[Text] = Unset,
                   mark: Optional[Text] = Unset)

  val errorMark:   Text = t"error"
  val warningMark: Text = t"warning"

  // Maps a diagnostic's `span` — in the WRAPPED source's 0-based coordinates — back into the user's
  // line: `bodyLine` is the wrapped line the user's first line sits on, `indent` the columns every
  // user line is shifted right by, `prefix` the extra columns on the FIRST line only (a
  // `final val x = ` binding prefix), and `userLines` how many lines the user typed. `Unset` when
  // the span falls outside the user's text (in the imports, or on a generated line after it); a
  // span running past the last user line is clipped to it.
  def userSpan(span: Span, bodyLine: Int, indent: Int, prefix: Int, userLines: Int)
  :   Optional[Span] =

    val start: Int = span.startLine.let(_.n0 - bodyLine).or(-1)
    val end:   Int = span.endLine.let(_.n0 - bodyLine).or(-1)

    if start < 0 || start >= userLines || end < start then Unset else
      def column(column: Optional[Ordinal], line: Int): Int =
        (column.let(_.n0).or(0) - indent - (if line == 0 then prefix else 0)).max(0)

      val endLine:   Int = end.min(userLines - 1)
      val endColumn: Int = if end > userLines - 1 then 0x3fff else column(span.endColumn, endLine)

      Span.area
        ( Ordinal.zerary(start), Ordinal.zerary(column(span.startColumn, start)),
          Ordinal.zerary(endLine), Ordinal.zerary(endColumn) )

  // Splits `tokens` (the user's line, in its own coordinates) at the boundaries of every notice's
  // span and marks the pieces inside one — `error` outranking `warning` where they overlap — so a
  // front-end can underline exactly the range the compiler pointed at. Tokens are walked with a
  // running line/column; the newline tokens `project` inserts advance the line. A zero-width span
  // (a diagnostic at a point) marks the single character at that point, so it still shows.
  def mark(tokens: List[Token], notices: List[Notice]): List[Token] =
    val spans: List[(Span, Int)] = notices.flatMap: (notice: Notice) =>
      val level: Int = notice.importance match
        case Compiler.Importance.Error   => 2
        case Compiler.Importance.Warning => 1
        case _                  => 0

      if level == 0 then Nil else notice.span.lay(Nil): (span: Span) => List((span, level))

    if spans.nil then tokens else
      var out: List[Token] = Nil
      var line: Int = 0
      var col:  Int = 0

      tokens.each: (token: Token) =>
        val text: Text = token.text

        if text.contains(t"\n") then
          out = token :: out
          line += text.count(_ == '\n')
          col = text.length - text.pinpoint(_ == '\n', bidi = Rtl).let(_.n0).or(-1) - 1
        else
          val length: Int = text.length

          // The half-open character range of each span that reaches this token's line, in the
          // token's own coordinates, paired with the level it marks at. A zero-width span (a
          // diagnostic at a point) covers the single character it points at, so it still shows.
          val ranges: List[((Int, Int), Int)] = spans.flatMap: (span, level) =>
            val startLine: Int = span.startLine.let(_.n0).or(-1)
            val endLine:   Int = span.endLine.let(_.n0).or(-1)

            if line < startLine || line > endLine then Nil else
              val startColumn: Int = span.startColumn.let(_.n0).or(0)
              val endColumn:   Int = span.endColumn.let(_.n0).or(Int.MaxValue)
              val from:   Int = (if line == startLine then startColumn - col else 0).max(0)
              val until0: Int = (if line == endLine then endColumn - col else length).min(length)

              val until: Int =
                if until0 <= from && startLine == endLine && startColumn == endColumn
                then (from + 1).min(length)
                else until0

              List(((from, until), level))

          // The level the character at `index` is marked at: the highest any covering span
          // assigns, and zero where none does.
          def level(index: Int): Int =
            ranges.fuse(0):
              val ((from, until), level) = next
              if index >= from && index < until then state.max(level) else state

          // The token split at the boundaries between equal runs, each piece carrying its mark.
          var start: Int = 0

          while start < length do
            var end: Int = start
            while end < length && level(end) == level(start) do end += 1
            val piece: Text = text.segment(start.z till end.z)

            val mark: Optional[Text] = level(start) match
              case 2 => errorMark
              case 1 => warningMark
              case _ => Unset

            out = token.copy(text = piece, mark = mark) :: out
            start = end

          col += length

      out.reverse

  // One tab-completion candidate. The Harlequin `Completion`'s `Syntax` signature is rendered
  // to text here so the reply serializes simply. `qualified` is the member's owner-qualified
  // name (`gossamer.Text#length`), the key documentation is looked up by; a command, a keyword
  // or a path has none.
  case class CompletionItem
    ( name: Text, kind: Text, signature: Text, qualified: Optional[Text] = Unset )

  // One binding an unfinished line has introduced into scope (see `Repl#scopeAt`): its `name`
  // where the user could write one (a lambda's `x`, a `using x: Foo`), or none for a synthetic
  // context-function parameter; its rendered type; and whether it is `contextual` — a `given`/
  // `using` binding an implicit search would find, as opposed to a plain value; and the `level`
  // of the block that introduced it, innermost first from 0, so a front-end can show which
  // wrapper each context came from.
  case class ScopeBinding(name: Optional[Text], tpe: Text, contextual: Boolean, level: Int = 0)

  // A key/value pair on the wire (an environment variable of a `Request.Context`).
  case class Pair(key: Text, value: Text)

  given pairDecodable: Pair is Tel.Decodable =
    import strategies.throwUnsafely
    Tel.DecodableDerivation.derived[Pair]

  // One persisted prompt-history entry: the exact submitted line. A struct (not a bare `Text`,
  // which BinTEL will not encode at the top level) so it frames cleanly; the client appends one
  // such record per submission to the project's history file and reads them back at startup.
  case class HistoryEntry(line: Text)

  // The wire types' codecs, anchored PURE and tactic-free. Anchoring (rather than deriving
  // inline at each use) keeps the derivation graph shallow enough to resolve under the REPL's
  // minimal predef; purity is required by `Bintel.read`'s context bound AND by the by-name
  // thunks through which the derivation summons each field's codec — which an anchor
  // parameterized by a (capturing) Tactic cannot supply. So each anchor imports
  // `strategies.throwUnsafely` (an UNSCOPED static tactic, exempt from capture tracking) as
  // its ambient tactic (for the primitives, whose declared types name their tactic's capture,
  // the instance is instead laundered with `unsafeAssumePure` under an `unsafely`-minted
  // tactic); a decode failure then throws rather than raises. Every flame decode site wraps
  // `Bintel.read` in `safely[Exception]`, which catches the throw, so a malformed frame still
  // yields `Unset` exactly as before.
  given textTelDecodable: Text is Tel.Decodable =
    unsafely(caps.unsafe.unsafeAssumePure(Tel.textDecodable))

  given intTelDecodable: Int is Tel.Decodable =
    unsafely(caps.unsafe.unsafeAssumePure(Tel.intDecodable))

  given booleanTelDecodable: Boolean is Tel.Decodable =
    unsafely(caps.unsafe.unsafeAssumePure(Tel.booleanDecodable))

  given tokenDecodable: Token is Tel.Decodable =
    import strategies.throwUnsafely
    Tel.DecodableDerivation.derived[Token]

  given completionItemDecodable: CompletionItem is Tel.Decodable =
    import strategies.throwUnsafely
    Tel.DecodableDerivation.derived[CompletionItem]

  given scopeBindingDecodable: ScopeBinding is Tel.Decodable =
    import strategies.throwUnsafely
    Tel.DecodableDerivation.derived[ScopeBinding]

  given historyEntryDecodable: HistoryEntry is Tel.Decodable =
    import strategies.throwUnsafely
    Tel.DecodableDerivation.derived[HistoryEntry]

  // `HistoryEntry` is encoded on its OWN (not only as a field of `Reply`), so its encoder is
  // anchored here — call-site auto-derivation infers a capturing `Self` that fails the override
  // check, exactly as for `Request`/`Reply`.
  given historyEntryEncodable: HistoryEntry is Tel.Encodable =
    Tel.EncodableDerivation.derived[HistoryEntry]

  // What a session request did — the `outcome` a `Reply.Session` carries, so the client can tell
  // success from failure. `Join`/`Create` (from `--join`/`--create`) each have a failure the other
  // lacks: joining a session that does not exist (`Missing`), or creating one whose name is taken
  // (`Exists`); a bare launch always `Created`s a fresh one. Transmitted as one of these text
  // tokens (a bare enum of singleton cases does not derive a Tel codec cleanly), matched by value.
  object SessionOutcome:
    val Created: Text = t"created"
    val Joined:  Text = t"joined"
    val Missing: Text = t"missing"
    val Exists:  Text = t"exists"

  // A request from a connected client. `id` is echoed in the reply so the client
  // can re-associate replies that arrive out of order (a fast `tokenize` may
  // overtake a slow `submit`). Serialized as JSON with a `kind` discriminator.
  enum Request:
    case Submit(id: Int, code: Text)
    case Tokenize(id: Int, code: Text)
    case Complete(id: Int, code: Text, offset: Int)
    case Quit(id: Int)
    // Switch this connection to the session named `name`, starting it under that name if it does
    // not exist; when `name` is empty, start (or keep) this connection's own session and report it.
    // This is the `/session` command's request and the bare-launch default.
    case Session(id: Int, name: Text)
    // Join the EXISTING session `name` (from `--join`), or fail with `SessionOutcome.Missing` if
    // there is none — never creating one.
    case Join(id: Int, name: Text)
    // Create a NEW session `name` (from `--create`), or fail with `SessionOutcome.Exists` if the
    // name is already taken — never switching to the existing one.
    case Create(id: Int, name: Text)
    // List every session's name WITHOUT touching this connection's current session — so a
    // `--session` tab-completion can enumerate the joinable sessions without leaving a throwaway
    // one behind (which a `Session` request's lazy current-session creation would).
    case SessionList(id: Int)
    // The connecting client's context — its working directory and environment — filed against the
    // connection's current session (and re-filed whenever it switches), so the ambient
    // `WorkingDirectory`/`Environment`/`System` a line sees are the client's (see `ReplContext`).
    // Answered with nothing.
    case Context(id: Int, workingDirectory: Text, environment: List[Pair])

  // A reply to a connected client, echoing the request's `id`. `highlight` is the
  // Harlequin tokenization of the submitted line. Serialized as JSON with a `kind`
  // discriminator.
  // `blocks`, under `Rendering.Exhibit`, is the reply's content as Pyrocosm blocks: a TEL
  // document of a `Block.Group`, since the model anchors TEL codecs and BinTEL's structural
  // derivation would need binary codecs for every type the model reaches (`Blocks.encode`
  // and `Blocks.decode`). Empty under the text renderings.
  enum Reply:
    // `language` is `classify`'s verdict: the code reads as natural language rather than Scala,
    // so the front-end may route it to an assistant instead of submitting it for evaluation.
    // `scope` is what the line has brought into scope SO FAR (an unfinished `unsafely:` has made an
    // `Unsafe` available; `xs.map { x =>` has bound `x`), for a front-end to show while the user
    // continues the line; empty for a line that opens no scope. See `Repl#scopeAt`.
    case Tokenized(id: Int, highlight: List[Token], incomplete: Boolean, language: Boolean,
                   scope: List[ScopeBinding])

    case Completed(id: Int, completions: List[CompletionItem])

    // `output` is the run's captured stdout/stderr (in order) plus any engine message, as plain
    // text; `spans` locates the captured runs within it, by stream, so a front-end can shade them.
    case Ran(id: Int, value: Optional[Text], output: Text, tpe: Optional[TypeText],
             name: Optional[Text], diagnostics: Text, highlight: List[Token],
             spans: List[OutputSpan], blocks: Text = t"")

    case Rejected(id: Int, diagnostics: Text, highlight: List[Token], blocks: Text = t"")

    case Threw(id: Int, output: Text, diagnostics: Text, highlight: List[Token],
               spans: List[OutputSpan], blocks: Text = t"")

    case Crashed(id: Int, diagnostics: Text, highlight: List[Token], blocks: Text = t"")
    case Failed(id: Int, message: Text)
    // Sent in async mode (`/set async`) immediately on submit: a placeholder acknowledgement. The
    // real result follows out-of-band later as an ordinary
    // `Ran`/`Threw`/`Rejected`/`Crashed`/`Failed` reply carrying this same `id`.
    case Pending(id: Int)
    // A chunk of the submission's stdout, streamed out-of-band as the run produces it (async mode),
    // so a front-end shows output as it appears rather than only in the final reply. Carries the
    // same `id`. `stream` is `out` or `err` (see `Repl.stdoutStream`).
    case Output(id: Int, chunk: Text, stream: Text)
    // The connection's current session `name`, plus `names` — every session on the server (for the
    // startup display and `/session` tab-completion) — and the request's `outcome`, which the
    // client uses to distinguish a create from a join and to detect a failed `--join`/`--create`
    // (one of the `SessionOutcome` tokens).
    case Session(id: Int, name: Text, names: List[Text], outcome: Text)
    // Every session's name, in answer to a `SessionList` request; touches no current session.
    case SessionList(id: Int, names: List[Text])
    // Pushed of the server's own accord while it warms up in the background (see `Repl#prime`):
    // `done` of `total` units of the work are finished, and `done == total` says it is over. The
    // `id` answers no request.
    case Warming(id: Int, done: Int, total: Int)
    // Pushed BEFORE the `Rejected` reply to a submission that failed for want of a given: advice
    // on the missing given is being sought, and will follow as an `Advised` with the same `id`.
    case Advising(id: Int)
    // The follow-up to `Advising`: the submission's diagnostics again, in the shape of `Rejected`,
    // now with Soundness's advice on the missing given (or as they were, if there was none).
    case Advised(id: Int, diagnostics: Text, highlight: List[Token], blocks: Text = t"")
    // Pushed as soon as a submission is known to have failed to compile, before its diagnostics
    // are rendered (which, for a type mismatch, may take a while): the reply is a rejection, and
    // is on its way. Carries the submission's `id`.
    case Diagnosing(id: Int)

  // Pure anchors for the top-level wire enums, on the same footing as the leaf codecs above, so
  // `Bintel.read[Request]`/`[Reply]` (whose context bound requires a pure instance) resolves.
  // `throwUnsafely` also covers the `VariantError` a sum derivation raises on an unrecognised
  // variant keyword.
  given requestDecodable: Request is Tel.Decodable =
    import strategies.throwUnsafely
    Tel.DecodableDerivation.derived[Request]

  given replyDecodable: Reply is Tel.Decodable =
    import strategies.throwUnsafely
    Tel.DecodableDerivation.derived[Reply]

  // The matching ENCODABLE anchors. Auto-derivation at the call site (`reply.bintel`) now
  // infers a capture variable for the derived instance's `Self`, which then fails the override
  // check against `Encodable.encoded`; deriving once here pins `Self` to the enum itself.
  given requestEncodable: Request is Tel.Encodable = Tel.EncodableDerivation.derived[Request]
  given replyEncodable: Reply is Tel.Encodable = Tel.EncodableDerivation.derived[Reply]

  // Highlights `code` with Harlequin's typechecked pipeline (the compiler
  // resolves symbols, so accents are accurate and each token carries its type).
  // Needs a typechecked `Highlight` (see `Repl#typed`); used for `submit`.
  def highlight(code: Text)(using Highlight): List[Token] = project(Scala.highlight(code))

  // Highlights `code` with Harlequin's standalone lexer — no compiler, so it is
  // fast enough to run on every keystroke for live editing (no type information).
  def tokenize(code: Text): List[Token] =
    project(Scala.highlight(code))

  // True when `code` is a syntactically-*incomplete* prefix of a Scala statement or
  // expression — an unclosed bracket, a trailing infix operator, `val x =` with no
  // right-hand side, `if (c)` with no body — as opposed to either complete or outright
  // malformed. A front-end uses this to decide what Enter does: insert a continuation
  // newline when incomplete, otherwise submit (a complete line runs; a malformed line also
  // runs, surfacing its error, rather than trapping the user mid-edit).
  //
  // It runs only Dotty's parser (no typer, no classpath, so it is cheap enough per
  // keystroke), reusing the parser's own notion of incompleteness: reaching EOF where more
  // input is required is reported through the reporter's *incomplete handler*, which is
  // distinct from an ordinary syntax error. So `1 +` is incomplete, but `1 ++ 2` (a real
  // error) is not — it submits and the compiler reports the problem.
  def incomplete(code: Text): Boolean =
    code.trim != t"" && {
      val outcome = probe(code)
      outcome.needsMore && !outcome.errors
    }

  // The parser's verdict on `code`, shared by `incomplete` and `classify`: whether it asked for
  // more input at EOF (an incomplete prefix), whether it reported a real syntax error, and the
  // offset of the first error. The position matters to `classify`: prose fails in its first word
  // or two, while typo'd Scala parses deep before failing, so it separates "not Scala at all"
  // from "Scala with a slip".
  private case class Probe(needsMore: Boolean, errors: Boolean, firstError: Int)

  private def probe(code: Text): Probe =
    val source    = DottySourceFile.virtual("<incomplete>", code.s)
    val reporter  = DottyStoreReporter()
    val base      = DottyContexts.ContextBase().initialCtx.fresh
    val context   = base.setReporter(reporter).withSource(source)
    var needsMore = false

    reporter.withIncompleteHandler((_, _) => needsMore = true) {
      DottyParsers.Parser(source)(using context).blockStatSeq()
      ()
    }

    var errors     = false
    var firstError = code.length

    reporter.removeBufferedMessages.foreach: diagnostic =>
      if diagnostic.level >= DottyInterfaces.Diagnostic.ERROR then
        errors = true

        if diagnostic.pos.exists && diagnostic.pos.start < firstError
        then firstError = diagnostic.pos.start

    Probe(needsMore, errors, firstError)

  // `code` extended with `ScopeInspector.marker` on a new line where the user's NEXT statement
  // would go, or `Unset` if no such extension parses. The marker is tried at the indentation of the
  // last non-blank line first (a sibling statement: after `unsafely:\n val x = 1` the next line is
  // another statement of the block), then one level deeper (the first statement of a block the last
  // line opens: after `unsafely:` alone, a same-indent line is a syntax error). Parser only, so it
  // is cheap enough to run on every keystroke; `Repl#scopeAt` typechecks the result.
  def scopeProbe(code: Text): Optional[Text] =
    val lines: List[Text] = code.lines

    // A brace-, parenthesis- or bracket-delimited scope (`xs.map { x =>`) is still open at the end
    // of the line, so the marker is followed by the closers, innermost first, that would complete
    // it — a colon-introduced block needs none.
    val closers: Text = unclosed(code).map { (closer: Char) => t"\n$closer" }.join

    lines.reverse.seek(_.trim != t"").let: last =>
      val indent: Int = last.length - last.skip(_.whitespace).length

      def candidate(depth: Int): Text =
        t"$code\n${t" "*depth}${ScopeInspector.marker}$closers"

      List(candidate(indent), candidate(indent + 2)).seek: text =>
        val outcome = probe(text)
        !outcome.needsMore && !outcome.errors

  // The closing delimiters for the brackets left open in `code`, innermost first — a lexical
  // approximation that skips string literals (with escapes) and line comments, which is all an
  // unfinished line's bracket structure needs.
  private def unclosed(code: Text): List[Char] =
    var stack: List[Char] = Nil
    var i: Int = 0

    // `at` is total on an index the loop has already bounded, so the character is read with
    // `.vouch`-free `.or`: a past-the-end read never happens, and the space it would yield ends
    // the inner scans harmlessly.
    def char(index: Int): Char = code.at(Ordinal.zerary(index)).or(' ')

    while i < code.length do
      char(i) match
        case '"' =>
          i += 1

          while i < code.length && char(i) != '"' do
            if char(i) == '\\' then i += 1
            i += 1

        case '/' if i + 1 < code.length && char(i + 1) == '/' =>
          while i < code.length && char(i) != '\n' do i += 1

        case '('             => stack = ')' :: stack
        case '['             => stack = ']' :: stack
        case '{'             => stack = '}' :: stack

        case ')' | ']' | '}' =>
          stack = stack match
            case _ :: rest => rest
            case _         => Nil

        case _               => ()

      i += 1

    stack

  // How a submitted line should be treated: as Scala (`Code`) — including malformed Scala, which
  // runs and surfaces its error — or as natural language (`Language`), which a front-end may hand
  // to an assistant instead of the compiler. Anything ambiguous is `Code`, so bare identifiers
  // (`help`) and Soundness's infix idioms (`x is Positive`, `2 of 5`) evaluate as they always did.
  enum Verdict:
    case Code, Language

  // The word tiers of the lexical classifier (see `lexicalScores`). `strongWords` are English
  // function words essentially never used as Scala identifiers. `weakWords` are the prepositions
  // and copulas Soundness idiomatically uses as infix methods (`x is Positive`, `2 of 5`,
  // `sorted by name`), so alone they signify nothing and count only beside a strong word; the
  // tier also absorbs the Scala keywords that double as everyday English (`this`, `if` would be
  // misleading here — those live in the keyword tiers below, weighted low for the same reason).
  // `hardKeywords` are distinctly Scala; `softKeywords` read as code but also occur in prose
  // (`what does this match`), so they count less.
  private val strongWords: Set[Text] =
    Set
      ( t"the", t"an", t"what", t"how", t"why", t"who", t"whose", t"whom", t"please", t"could",
        t"would", t"should", t"you", t"your", t"yours", t"me", t"my", t"mine", t"does", t"did",
        t"done", t"are", t"were", t"was", t"am", t"we", t"us", t"our", t"ours", t"they", t"them",
        t"their", t"theirs", t"he", t"she", t"him", t"her", t"hers", t"his", t"there", t"hello",
        t"thanks", t"thank" )

  private val weakWords: Set[Text] =
    Set
      ( t"is", t"of", t"by", t"in", t"on", t"to", t"at", t"as", t"and", t"or", t"from", t"has",
        t"have", t"had", t"be", t"been", t"being", t"it", t"its", t"that", t"this", t"not", t"no",
        t"but", t"so", t"with", t"when", t"can", t"will", t"into", t"over", t"under", t"all",
        t"any", t"some", t"more", t"than" )

  private val hardKeywords: Set[Text] =
    Set
      ( t"val", t"var", t"def", t"trait", t"enum", t"extension", t"given", t"import", t"export",
        t"package", t"yield", t"sealed", t"override", t"implicit", t"lazy", t"private",
        t"protected", t"abstract", t"final", t"derives", t"using", t"extends", t"super", t"opaque",
        t"inline", t"transparent", t"infix" )

  private val softKeywords: Set[Text] =
    Set
      ( t"if", t"then", t"else", t"do", t"while", t"for", t"new", t"case", t"match", t"object",
        t"class", t"type", t"catch", t"try", t"finally", t"throw", t"return", t"true", t"false",
        t"null" )

  // The characters that read as code when they appear outside a string literal. Deliberately
  // excludes the punctuation prose also uses — `,`, `.`, `?`, `!`, quotes — with selections
  // (`foo.bar`) and trailing `?` handled as their own features instead.
  private val symbolChars: Text = t"=<>+-*/%&|!^~#\\$$(){}[]:;@_"

  // A word containing an apostrophe in contraction position (`don't`, `it's`, `t'appelles`) — but
  // not a character literal's trailing quote, which scans into its word (`'a'` yields `a'`).
  private def contraction(word: Text): Boolean =
    val index: Int =
      word.where(_ == '\'').lay(word.where(_ == '’').let(_.n0).or(-1))(_.n0)

    val after = word.length - index - 1

    index >= 1 && after >= 1 && (index >= 2 || after >= 2)

  // A word with a non-ASCII letter: prose in a language the word tiers cannot see. (Unicode
  // identifiers are legal Scala, but vanishingly rare at a REPL prompt next to this.)
  private def accented(word: Text): Boolean =
    word.exists: char => char > 127 && char.letter

  // An uppercase letter after the first character alongside a lowercase one: camelCase, or a
  // library name like `ListBuffer` — code-shaped either way.
  private def mixedCase(word: Text): Boolean =
    word.skip(1).exists(_.majuscular) && word.exists(_.minuscular)

  // The parser-free lexical evidence for `classify`, from one scan of `code`: the prose-shaped
  // score, the code-shaped score, and how many strong-tier English words contributed. The scan
  // collects the alphabetic words (letters plus apostrophes, with string-literal contents
  // skipped), which separator characters lie between them, and the code-shaped characters; the
  // features are then: strong/weak/keyword word hits, contractions, accented words, camelCase,
  // symbol density, `foo.bar` selections, long runs of whitespace-separated bare words (prose is
  // one long run; Scala's grammar rarely tolerates four), and a trailing question mark. Input of
  // one or two words, or with a leading space (the escape hatch), is summarily code.
  private def lexicalScores(code: Text): (Int, Int, Int) =
    def char(index: Int): Char = code.at(Ordinal.zerary(index)).or(' ')

    if code.length == 0 || char(0) == ' ' || char(0) == '\t' then (0, 10, 0) else
      // Each word, paired with whether only whitespace separated it from the word before it.
      var words: List[(Text, Boolean)] = Nil
      var symbols  = 0
      var dotted   = 0
      var strings  = 0
      var sepClean = true
      var i        = 0

      while i < code.length do
        val ch = char(i)

        if ch.letter then
          val start = i

          while i < code.length && (char(i).letter || char(i) == '\'' || char(i) == '’') do i += 1

          words = (code.segment(start.z till i.z), sepClean) :: words
          sepClean = true
        else
          if ch == '"' then     // skip a string literal: its content is not the user's own prose
            strings += 1
            i += 1

            while i < code.length && char(i) != '"' do
              if char(i) == '\\' then i += 1
              i += 1
          else if !ch.whitespace then
            if symbolChars.contains(ch) then symbols += 1

            if ch == '.' && i > 0 && i + 1 < code.length && char(i - 1).alphanumeric &&
              char(i + 1).letter
            then dotted += 1

          if !ch.whitespace then sepClean = false
          i += 1

      // A `Sequence`, not a `List`: the scoring pass below indexes it, and looks at each word's
      // neighbours as well as the word itself.
      val scanned: Sequence[(Text, Boolean)] = words.reverse.to[Sequence]
      val count = scanned.size

      if count <= 2 then (0, 10, 0) else
        // The length of the maximal whitespace-only-separated run each word belongs to, from the
        // `bare` flags: a run ends where a word was NOT cleanly separated from its predecessor.
        val longest: Int =
          val (best, run) = scanned.fuse((0, 0)):
            val (_, bare) = next
            val (best, run) = state
            if bare && run > 0 then (best.max(run + 1), run + 1) else (best.max(1), 1)

          best.max(run)

        def word(k: Int): Optional[Text] = scanned.at(Ordinal.zerary(k)).let(_(0))
        def strongAt(k: Int): Boolean = word(k).let(_.lower).lay(false)(strongWords.has(_))

        var prose     = 0
        var codeish   = symbols.min(8) + 2*dotted.min(3) + strings.min(2)
        var strong    = 0
        var accents   = 0
        var camels    = 0
        var k         = 0

        while k < count do
          val word  = scanned.at(Ordinal.zerary(k)).let(_(0)).or(t"")
          val lower = word.lower

          if strongWords.has(lower) then
            strong += 1
            prose  += 3
          else if contraction(word) then
            prose += 3
          else if weakWords.has(lower) then
            if strongAt(k - 1) || strongAt(k + 1) then prose += 1
          else if hardKeywords.has(lower) then
            codeish += 2
          else if softKeywords.has(lower) then
            codeish += 1

          if accents < 2 && accented(word) then
            accents += 1
            prose   += 3

          if camels < 3 && mixedCase(word) then
            camels  += 1
            codeish += 2

          k += 1

        prose += (if longest >= 7 then 6 else if longest >= 5 then 4
                  else if longest == 4 then 3 else 0)

        val trimmed = code.trim

        if trimmed.length > 1 && trimmed.ends(t"?") &&
          trimmed.at(Ordinal.zerary(trimmed.length - 2)).lay(false)(_.letter)
        then prose += 2

        (prose, codeish, strong)

  // The parser-free code-vs-language score: positive when `code` reads more like prose than like
  // Scala. One linear scan, so a front-end can run it synchronously on every keystroke as the
  // provisional verdict before the server's `classify` (which refines it with the parser's
  // evidence) arrives. Strongly negative for short input and for a leading space, which always
  // read as code.
  def proseScore(code: Text): Int =
    val (prose, codeish, _) = lexicalScores(code)
    prose - codeish

  // Whether `code` is Scala (`Code`) — even Scala with a typo, which should run and surface its
  // error — or natural language (`Language`), which a front-end may route to an assistant. The
  // lexical evidence is refined by the parser's: cleanly-parsing input is code unless it leans on
  // strong English words (prose can parse "by accident", as a bare infix chain, but such a chain
  // has no strong English words); input the parser rejects almost immediately leans language,
  // while an error deep into the line reads as code with a slip. Anything ambiguous — including
  // everything of one or two words — is `Code`, preserving the REPL's existing behaviour; a
  // `/`-command or a leading space (the escape hatch for a misclassified line) is always `Code`.
  def classify(code: Text): Verdict =
    if code.blank || code.starts(t"/") then Verdict.Code else
      val (prose, codeish, strong) = lexicalScores(code)
      val outcome                  = probe(code)

      val score =
        if !outcome.errors then prose - codeish - (if strong == 0 then 3 else 0)
        else
          val fraction = outcome.firstError.toDouble/code.length.max(1)
          prose - codeish + (if fraction < 0.25 then 2 else if fraction > 0.6 then -1 else 0)

      if score >= 3 then Verdict.Language else Verdict.Code

  private def project(source: SourceCode): List[Token] =
    // `SourceCode.lines` is a frozen `Array`, so it crosses to a `List` through its readable view.
    val lines: List[List[Token]] = source.lines.to[List].map: line =>
      line.map: (token: harlequin.SourceCode.Token) =>
        Token
          ( token.text,
            token.accent.toString.tt.lower,
            token.meta.let(_.tpe.qualified),
            token.role.let(_.toString.tt.lower) )

    // `SourceCode.lines` was split on (and dropped) the newlines, so re-insert a
    // newline token between consecutive lines — otherwise multi-line code collapses
    // to a single line on the client and its cursor maths drift apart.
    lines match
      case head :: rest =>
        val separated: List[List[Token]] = rest.map: (line: List[Token]) =>
          List(Token(t"\n", t"unparsed", Unset)) + line

        head + separated.flat

      case _ => Nil

  // Tab completions at character `offset` in `code`, from Harlequin's typechecked
  // pipeline (so it needs the session's `Scalac` and compile classpath). `context` is the
  // session scope — the persistent imports and the prior wrapper objects — emitted as
  // top-level lines before the code so completion sees the same names a real line would:
  // names from an earlier `import soundness.*` (so `Ou` completes to `Out`), prior
  // definitions, and bare first-token identifiers as well as member selections. An import
  // line is completed in import position (a package/member path); anything else is wrapped
  // as `val __completion = <code>` so a bare expression is valid to complete against. The
  // caret is shifted past the whole prefix. Each candidate's `Syntax` signature is rendered
  // to text for the wire, abbreviated against `imports` — the session scope — so a completion for a
  // session-defined member reads as the user would write it (`Foo.Bar.type`, not
  // `<empty>.rs$line$3.Foo.Bar.type`), exactly as the result line and diagnostics do.
  def complete(context: List[Text], code: Text, offset: Int, imports: Syntax.Imports)
    ( using highlight: Highlight )
  :   List[CompletionItem] =

    // Completion is computed with semantic diagnostics OFF. Completions never show a diagnostic,
    // but the compiler tries every extension method in scope against the receiver and builds a
    // message for each attempt that fails — and under `-Zsemantic-diagnostics` that message
    // pickles its types: wasted work at best, and at worst unbounded (a found type the pickler
    // cannot write sends it into the pickler again, until the heap is gone). Only the
    // completion's own compiler is affected: a submission on the same session still renders
    // its diagnostics semantically.
    given Highlight = new Highlight:
      def depth: Highlight.Depth = highlight.depth

      val compilation: Optional[Highlight.Compilation] = highlight.compilation.let: compilation =>
        new Highlight.Compilation:
          def arguments: List[Text] = compilation.arguments.filter(_ != semanticDiagnostics)
          def classpath: Text = compilation.classpath
          def compiler(): dotty.tools.dotc.Compiler = compilation.compiler()
          override def context(): Optional[DottyContexts.Context] = compilation.context()

    val contextLines: Text = context.map { (line: Text) => t"$line\n" }.join

    // The completion point can sit inside a DEFINITION, not just a bare expression — e.g.
    // `def foo() = System.o`, `val x = System.o`, or a nested `class C { def m = System.o }`.
    // `val __completion = <code>` only parses when `<code>` is an expression (`val __ = def f = …`
    // is a syntax error), which is why completing inside a `def`/`val`/`class` body previously
    // produced nothing. Wrapping in a BLOCK — `val __completion = { <code> }` — accepts ANY
    // statement (a definition, an expression, even an import), so completion works anywhere in the
    // line. A line that IS an import is still placed at top level, where a bare `import` is valid.
    val importLine: Boolean = code.trim.starts(t"import ")

    val prefix: Text =
      if importLine then contextLines else t"${contextLines}val __completion = {\n"

    val suffix:  Text = if importLine then t"" else t"\n}"
    val wrapped: Text = t"$prefix$code$suffix"
    val caret:   Int  = prefix.length + offset

    // Harlequin now merges prophesy keyword completions into `completions` itself, but computed
    // against the WRAPPED text (whose `val __completion = {` prefix skews the lexeme context).
    // flame supplies keywords from the raw line via `keywordCompletions`, so harlequin's keyword
    // items are dropped here — otherwise every keyword would be offered twice.
    Scala.highlight(wrapped, caret = caret.z).completions.lay(Nil): completions =>
      completions.items.filter(_.kind != prophesy.Completion.Kind.Keyword).map: item =>
        CompletionItem
          ( item.name, item.kind.toString.tt, item.signature.text(using imports), item.qualified )

  // Completion's cursor analysis — `memberBase`, `infixBase` and the identifier and
  // expression scans beneath them — lives in `harlequin.Fragment`, which is called directly.
  // These two remain only because `Fragment`'s equivalents are private to it (Soundness #1990);
  // they are the last of flame's copies, and go when harlequin exposes its own.
  private def identifierChar(char: Char): Boolean = char.isLetterOrDigit || char == '_'

  // Every Scala 3 keyword, hard and soft — needed to reject a keyword as a fresh binding name
  // (`freeName`, `freeBindingName`) and to recognise one in a definition header.
  private val allKeywords: Set[Text] =
    Set(t"abstract", t"case", t"catch", t"class", t"def", t"do", t"else", t"enum", t"export",
        t"extends", t"false", t"final", t"finally", t"for", t"given", t"if", t"implicit",
        t"import", t"lazy", t"match", t"new", t"null", t"object", t"override", t"package",
        t"private", t"protected", t"return", t"sealed", t"super", t"then", t"this", t"throw",
        t"trait", t"true", t"try", t"type", t"val", t"var", t"while", t"with", t"yield",
        t"as", t"derives", t"end", t"extension", t"infix", t"inline", t"opaque", t"open",
        t"transparent", t"using")

  // Keyword completion (the Scala compiler offers none), via Soundness's prophesy engine:
  // `harlequin.Lexis.context` extracts the partial identifier at the cursor and the reversed
  // lexeme context before it (tokenized depth — no compiler run), and prophesy's corpus-derived
  // pattern tree (`ScalaKeywords.pattern`, 98% recall over the Soundness corpus) looks up the
  // keywords plausible there. This replaces flame's former hand-curated token classifier.
  // Returns the matching keyword candidates AND whether the grammar expects a FRESH NAME at the
  // cursor (`val x…`, `def na…` — prophesy's `TermBinding`/`TypeBinding` expectation), where the
  // compiler's name/member completions are noise the caller should suppress.
  def keywordCompletions(code: Text, offset: Int): (List[CompletionItem], Boolean) =
    val (prefix, context) = Lexis.context(code, offset.z)
    val found = prophesy.ScalaKeywords.pattern(context)
    val words = prefix.lay(found.keywords): partial => found.keywords.filter(_.starts(partial))
    val items = words.to[List].order(_.s).map(CompletionItem(_, t"keyword", t""))

    val binding =
      found.expectation == prophesy.KeywordPattern.Expectation.TermBinding ||
        found.expectation == prophesy.KeywordPattern.Expectation.TypeBinding

    (items, binding)

  // Which command a setting is toggled through: `/set` for compiler options (diagnostics, the
  // syntax mode, the `experimental` master switch), `/language` for `import language.*` features.
  enum Kind:
    case Set, Language

  // A toggleable setting: the user-facing `name`, the scalac `flag` it adds to every subsequent
  // line's compile, a short `description`, the `kind` (which command addresses it), and whether it
  // is an EXPERIMENTAL language feature (`import language.experimental.*`) — those become available
  // only after `/set experimental`. Held as raw flag text (rather than anthology's version-typed
  // `scalacOptions`) so flame can build `Scalac.Option[version](flag)` directly for its `version`.
  case class Setting
    ( name: Text, flag: Text, description: Text, kind: Kind, experimental: Boolean = false )

  // Every recognised setting. `/set` covers the compiler options; `/language` covers `import
  // language.*` features — the plain ones always, the experimental ones only once `experimental` is
  // on. (`async` is a session toggle, not a compiler flag, so it is handled separately, not listed
  // here.) Order is the listing order of `/set` / `/language` with no argument.
  val settings: List[Setting] =
    import Kind.*

    List
      ( Setting(t"experimental", t"-experimental",
          t"allow experimental language features and definitions", Set),
        Setting(t"explain", t"-explain", t"print a detailed explanation for each error", Set),
        Setting(t"explicit-nulls", t"-Yexplicit-nulls",
          t"treat reference types as non-nullable (Null is a separate type)", Set),
        Setting(t"deprecation", t"-deprecation", t"warn about uses of deprecated APIs", Set),
        Setting(t"feature", t"-feature",
          t"warn about advanced language features that should be enabled explicitly", Set),
        Setting(t"new-syntax", t"-new-syntax",
          t"require the new `then`/`do`-free control-flow syntax", Set),
        // Off by default, unlike flame's own build, because it is a trade rather than a free win:
        // the compiler gives inlined code SYNTHETIC line numbers, decodable only through the SMAP,
        // and mandible reads the raw `LineNumberTable` — so with this on, `/bytecode` reports those
        // synthetic lines for inlined instructions. A user's own line is usually a thin wrapper,
        // and the chain INTO Soundness is already recoverable from the Soundness classfiles, so the
        // default keeps `/bytecode` honest and this offers the deeper view on request.
        Setting(t"jsr45", t"-Zinline-source-maps",
          t"expand inlined code in stack traces (makes /bytecode line numbers synthetic)", Set),

        // Plain `import language.*` features.
        Setting(t"postfixOps", t"-language:postfixOps",
          t"allow postfix operator notation", Language),
        Setting(t"implicitConversions", t"-language:implicitConversions",
          t"allow the definition and use of implicit conversions", Language),
        Setting(t"reflectiveCalls", t"-language:reflectiveCalls",
          t"allow structural-type member access via reflection", Language),
        Setting(t"dynamics", t"-language:dynamics",
          t"allow defining classes that extend `scala.Dynamic`", Language),
        Setting(t"existentials", t"-language:existentials",
          t"allow writing existential types explicitly", Language),
        Setting(t"strictEquality", t"-language:strictEquality",
          t"require a `CanEqual` instance for `==` / `!=`", Language),
        Setting(t"adhocExtensions", t"-language:adhocExtensions",
          t"allow extending a non-`open` class from another file", Language),
        Setting(t"unsafeNulls", t"-language:unsafeNulls",
          t"relax null-checking (nullable references usable as non-null)", Language),

        // `import language.experimental.*` features — available only after `/set experimental`.
        Setting(t"captureChecking", t"-language:experimental.captureChecking",
          t"enable experimental capture checking", Language, experimental = true),
        Setting(t"saferExceptions", t"-language:experimental.saferExceptions",
          t"enable the checked-exceptions (`saferExceptions`) feature", Language,
          experimental = true),
        Setting(t"pureFunctions", t"-language:experimental.pureFunctions",
          t"enable pure-function types (part of capture checking)", Language, experimental = true),
        Setting(t"namedTuples", t"-language:experimental.namedTuples",
          t"enable named tuples", Language, experimental = true),
        Setting(t"modularity", t"-language:experimental.modularity",
          t"enable experimental modularity features", Language, experimental = true),
        Setting(t"betterFors", t"-language:experimental.betterFors",
          t"enable the improved `for`-comprehension desugaring", Language, experimental = true),
        Setting(t"erasedDefinitions", t"-language:experimental.erasedDefinitions",
          t"allow `erased` parameters and definitions", Language, experimental = true),
        Setting(t"genericNumberLiterals", t"-language:experimental.genericNumberLiterals",
          t"enable generic number literals via `FromDigits`", Language, experimental = true) )

  // The `/language` features to offer in completion for `partial`: the plain ones always, the
  // experimental ones only when `experimentalOn`. Each item's name is the bare feature name,
  // inserted after the `/language ` prefix (the front-ends complete the argument, not the whole
  // line).
  def languageCompletions(partial: Text, experimentalOn: Boolean): List[CompletionItem] =
    settings
    . filter: setting => setting.kind == Kind.Language && (!setting.experimental || experimentalOn)
    . filter: setting => setting.name.starts(partial)
    . map: setting => CompletionItem(setting.name, t"command", setting.description)

  // Filesystem tab-completions for `/classload <partial>`: the entries of the directory the partial
  // points into whose names extend the partial's final segment. Each is returned as a WHOLE-LINE
  // `/classload <path>` candidate — a path is not an identifier, so both front-ends replace the
  // whole line (they already do so for a `/`-prefixed candidate) rather than splicing at an
  // identifier boundary. A directory gets a trailing `/`, so a further Tab drills into it. A
  // relative partial is resolved against the process working directory (`user.dir`); an absolute
  // one against the filesystem root. Hidden entries appear only when the partial's final segment
  // itself starts with `.`.
  def classloadCompletions(partial: Text)(using System): List[CompletionItem] =
    val cwd:     Text = safely(System.properties.user.dir()).or(t"/")
    val slash:   Int  = partial.pinpoint(_ == '/', bidi = Rtl).let(_.n0).or(-1)
    val dirPart: Text = if slash < 0 then t"" else partial.keep(slash + 1)
    val prefix:  Text = if slash < 0 then partial else partial.skip(slash + 1)

    val baseText: Text =
      if partial.starts(t"/") then (if dirPart == t"" then t"/" else dirPart)
      else if dirPart == t"" then cwd
      else t"$cwd/$dirPart"

    val children: List[Path on Linux] =
      safely(baseText.as[Path on Linux]).lay(Nil): base => safely(base.children.to[List]).or(Nil)

    children
    . filter: path => path.name.starts(prefix)
    . filter: path => prefix.starts(t".") || !path.name.starts(t".")
    . order(_.name.s)
    . map: (path: Path on Linux) =>
        val name:  Text    = path.name
        import filesystemOptions.dereferenceSymlinks
        val isDir: Boolean = safely(path.entry() == Directory).or(false)
        val label: Text    = t"$dirPart$name${if isDir then t"/" else t""}"
        CompletionItem(t"/classload $label", if isDir then t"directory" else t"file", t"")

  // The help text of `/language`, too long to sit in its row of `slashCommands`.
  private val languageHelp: Text =
    t"enable a Scala `language` feature (its argument is completed per session)"

  // The `/`-commands the engine itself recognises, with help text. Front-ends offer these
  // as completions when a line begins with `/`; the CLI appends its own client-only
  // commands (`/disconnect`, `/quit`) to these. `/set` is listed ONCE, with a trailing space,
  // so that completing it leaves the cursor ready for its subcommand — which the next Tab
  // completes from `setCompletions` — rather than every `/set <name>` crowding out the other
  // commands in the listing.
  val slashCommands: List[(Text, Text)] =
    List
      ( t"/context"  -> t"show the imports currently in scope",
        t"/set "     -> t"enable or disable a compiler setting or session mode (Tab lists them)",
        t"/language" -> languageHelp,
        t"/tasty"    -> t"show the rendered TASTy (typed AST) of an expression",
        t"/bytecode" -> t"show the JVM bytecode of an expression or definition",
        t"/unimport" -> t"remove an earlier import from scope (by the tokens it was imported with)",
        t"/classpath" -> t"show the current classpath",
        t"/classload" -> t"add a JAR file or directory to the classpath",
        t"/interrupt" -> t"stop the lines that are still running" )

  // The `/set` subcommands, each as a WHOLE-LINE `/set <name>` item (so a front-end inserts it as
  // it would a command) of kind `setting` — which the CLI renders with the same command/parameter
  // colouring as the prompt gives a typed `/set <name>`.
  val setSubcommands: List[(Text, Text)] =
    List(t"async" -> t"evaluate submissions asynchronously (slow results arrive later)") +
      settings.filter(_.kind == Kind.Set).map: setting => setting.name -> setting.description

  def setCompletions(prefix: Text): List[CompletionItem] =
    setSubcommands
    . map: (name, help) => (t"/set $name", help)
    . filter: (name, _) => name.starts(prefix)
    . map: (name, help) => CompletionItem(name, t"setting", help)

  // Completions for a `/`-command line: past `/set `, its subcommands; otherwise the commands.
  def slashCompletions(prefix: Text): List[CompletionItem] =
    if prefix.starts(t"/set ") then setCompletions(prefix)
    else slashCommands.filter { (name, _) => name.starts(prefix) }.map: (name, help) =>
      CompletionItem(name, t"command", help)

  // The leading tokens of the `/`-commands the ENGINE recognises (`/set`, `/context`, `/tasty`, …),
  // so a front-end can tell a real command from a typo without hard-coding the list.
  // Connection-level commands (`/session`, `/clear`, `/quit`, `/disconnect`) belong to the
  // front-end and are handled before this check.
  lazy val commandTokens: Set[Text] =
    slashCommands.map { (entry: (Text, Text)) => entry(0).cut(t" ").head }.to[Set]

  // True when `line` begins with a `/`-command the engine recognises. Used by both front-ends to
  // give the identical `unknown command` message (see `messages.unknownCommand`) for anything else.
  def isCommand(line: Text): Boolean = commandTokens.has(line.cut(t" ").head)

  // The user-facing status/notice lines that BOTH front-ends show, kept here so the CLI and the web
  // stay word-for-word identical. Each is a complete line, e.g. `/tasty` usage, already do); the
  // front-end adds its own trailing newline (CLI) or styling (web).
  // The request a reply answers, for whoever correlates them.
  def replyId(reply: Reply): Int = reply match
    case Reply.Tokenized(id, _, _, _, _)         => id
    case Reply.Completed(id, _)                  => id
    case Reply.Ran(id, _, _, _, _, _, _, _, _)   => id
    case Reply.Rejected(id, _, _, _)             => id
    case Reply.Threw(id, _, _, _, _, _)          => id
    case Reply.Crashed(id, _, _, _)              => id
    case Reply.Failed(id, _)                     => id
    case Reply.Pending(id)                       => id
    case Reply.Output(id, _, _)                  => id
    case Reply.Session(id, _, _, _)              => id
    case Reply.SessionList(id, _)                => id
    case Reply.Warming(id, _, _)                 => id
    case Reply.Advising(id)                      => id
    case Reply.Advised(id, _, _, _)              => id
    case Reply.Diagnosing(id)                    => id

  // The id a request's reply must echo, so that a failure to answer it can still be reported
  // against the right entry (`Sessions#converse`).
  def requestId(request: Request): Int = request match
    case Request.Submit(id, _)      => id
    case Request.Tokenize(id, _)    => id
    case Request.Complete(id, _, _) => id
    case Request.Quit(id)           => id
    case Request.Session(id, _)     => id
    case Request.Join(id, _)        => id
    case Request.Create(id, _)      => id
    case Request.SessionList(id)    => id
    case Request.Context(id, _, _)  => id

  // A failure to answer request `id`: its message after the label of its bolt code, as
  // `fulminate.Error#labelled` writes one. A `Failed` reply carries nothing but its message, which
  // every front-end shows as it is, so the code travels in it.
  def failed(id: Int, bolt: fulminate.Bolt, message: Text): Reply.Failed =
    Reply.Failed(id, t"${bolt.label} $message")

  object messages:
    def session(name: Text): Text = t"Session $name"

    def sessionList(name: Text, names: List[Text]): Text =
      t"Session $name — available: ${names.join(t", ")}"

    def switched(name: Text): Text = t"Switched to session $name"
    def started(name: Text): Text = t"Started session $name"
    def noSession(name: Text): Text = t"No session named '$name'"
    def sessionExists(name: Text): Text = t"A session named '$name' already exists"

    def unknownCommand(line: Text): Text = t"Unknown command: $line"

    // What `/interrupt` answers: how many lines it has asked to stop, and how many that were
    // asked before are running still.
    def interrupting(lines: Int, strays: Int): Text =
      def count(n: Int): Text = if n == 1 then t"1 line" else t"${n.toString.tt} lines"

      val asked: Text = if lines == 0 then t"Nothing is running" else t"Interrupting ${count(lines)}"

      if strays == 0 then asked
      else t"$asked; ${count(strays)} interrupted earlier ${if strays == 1 then t"has" else t"have"} not stopped"

    val interrupted: Text = t"Interrupted"

    val interruptedRunning: Text =
      t"Interrupted, but the line has not stopped: it is still running in the background, and " +
        t"what it defines cannot be used"

    // An import's confirmation, one per clause, as the engine's message after the run's output;
    // a front-end recognises it by `importedClause` to show it as a notice.
    def imported(clause: Text): Text = t"imported $clause"

    def importedClause(line: Text): Optional[Text] =
      if line.starts(t"imported ") then line.skip(t"imported ".length) else Unset

    // A setting's confirmation, `experimental enabled`, as the engine's message; a front-end
    // recognises it by `toggledSetting` to show it as a notice.
    def toggled(name: Text, enabled: Boolean): Text =
      t"$name ${if enabled then t"enabled" else t"disabled"}"

    def toggledSetting(line: Text): Optional[(Text, Boolean)] = line.cut(t" ") match
      case List(name, t"enabled")  => (name, true)
      case List(name, t"disabled") => (name, false)
      case _                       => Unset

    val serverRestarted: Text =
      t"The server restarted — your previous session (definitions, imports and settings) was lost"

  // An expression's type in the two forms the REPL needs: `precise` is what the result line reports
  // and what the minted binding is actually given; `widened` is what the binding's NAME is taken
  // from. They differ only for singleton (constant) types — see `resultType`.
  case class ResultType(precise: Syntax, widened: Syntax)

  // A result's rendered type, as the front-ends display it. `base` is set only where the type is a
  // SINGLETON and so is strictly narrower than the type it widens to — `42` to `Int`, `"hello"` to
  // `String` — and then carries that wider type, which is shown after a `<:` and dimmed: the
  // precise type is the result's real type and reads at full strength, while its base is context.
  case class TypeText(text: Text, base: Optional[Text] = Unset):
    // The whole type as one unstyled string, for the contexts that have no way to dim the base.
    def plain: Text = base.lay(text): widened => t"$text <: $widened"

  // A rendered type which also knows what its names are: `names` maps each name the text shows
  // (`Xml`) to the address of what it names (`xylophone.Xml`), which is the key its
  // documentation is found by. It is a `TypeText` and travels as one — the wire's codecs are
  // derived from `TypeText` and see no more — so the names live only where the type was
  // rendered, in the engine, which writes them into the reply's blocks as each token's hint.
  final class NamedTypeText(text: Text, base: Optional[Text], val names: Map[Text, Text])
  extends TypeText(text, base)

  // The names a type's rendering may show, each with the address of what it names: every
  // designator anywhere in the trees, by its last name. A name which two different designators
  // share is left out, since the text alone does not say which of them a mention is. The walk
  // names each kind of node, since the lists and ledgers a tree holds are Soundness's own, which
  // are neither standard-library collections nor products for a walk to find its way through.
  def typeNames(syntaxes: List[Syntax]): Map[Text, Text] =
    var found: List[Syntax.Designator] = Nil

    def collect(syntax: Syntax): Unit = syntax match
      case Syntax.Simple(designator)             => found = designator :: found
      case Syntax.Value(designator)              => found = designator :: found
      case Syntax.Symbolic(_)                    => ()
      case Syntax.Primitive(_)                   => ()
      case Syntax.Projection(base, _)            => collect(base)
      case Syntax.Infix(left, _, right)          => collect(left); collect(right)
      case Syntax.Prefix(_, right)               => collect(right)
      case Syntax.Suffix(left, _)                => collect(left)
      case Syntax.Application(left, elements, _) => collect(left); elements.each(collect)
      case Syntax.Selection(left, _)             => collect(left)
      case Syntax.Named(_, _, syntax)            => collect(syntax)
      case Syntax.Sequence(_, syntaxes)          => syntaxes.each(collect)
      case Syntax.Compound(syntaxes)             => syntaxes.each(collect)
      case Syntax.Match(scrutinee, cases)        => collect(scrutinee); cases.each(collect)
      case Syntax.Capturing(base, refs)          => collect(base); refs.let(_.each(collect))

      case Syntax.Structural(syntax, types, terms) =>
        collect(syntax)
        types.values.each(collect)
        terms.values.each(collect)

      case Syntax.Declaration(_, syntaxes, result) =>
        syntaxes.each(collect)
        collect(result)

      case Syntax.Function(parameters, _, _, refs, result) =>
        collect(parameters)
        refs.each(collect)
        collect(result)

    syntaxes.each(collect)

    val named: List[(Text, Text)] = found.map: (designator: Syntax.Designator) =>
      designator.name -> designator.qualified

    val unique: List[(Text, Text)] = named.filter: (pair: (Text, Text)) =>
      named.all { (other: (Text, Text)) => other(0) != pair(0) || other(1) == pair(1) }

    Map(unique*)

  // The Scala type of an expression, read from a typechecked highlight of
  //
  //     <context>
  //     final val __result = <code>
  //     val __base = __result
  //
  // where each binding's token carries its resolved type as a `Syntax`. The context (the session's
  // imports and prior wrapper objects) is prepended so the type resolves even for expressions that
  // use session definitions. Only meaningful for expression lines (statements have no value).
  //
  // `final val`, not `val`, is what makes the REPL precise about constants. An ordinary `val`
  // WIDENS a singleton type, so `42` would be reported as `Int` — but that widening is an artifact
  // of the probe, not of the user's code, so it is simply misinformation. A `final val` keeps the
  // singleton, and `expressionCode` mints the real binding as a `final val` too, so the type shown
  // is genuinely the binding's type. Note that this reports only the widening the USER's own code
  // performs: a probe of `{ val x = 40 + 2; x }` is still `Int`, because `x` is an ordinary `val`,
  // while `{ val y: 42 = 42; y }` is `42`, because that is what the user declared.
  //
  // `__base` re-binds the result through an ORDINARY `val`, which widens the singleton straight
  // back to `Int`/`String`/`Boolean`. That is what `baseName` reads, so a precisely-typed `42` is
  // still named `int` rather than falling back to `resN`. Both types come from the one compile.
  def resultType(context: List[Text], code: Text)(using Highlight): Optional[ResultType] =
    val contextLines: Text = context.map { (line: Text) => t"$line\n" }.join

    val highlighted =
      Scala.highlight(t"${contextLines}final val __result = $code\nval __base = __result")

    val tokens = highlighted.lines.to[List].flat

    def typeOf(binding: Text): Optional[Syntax] =
      tokens.seek(_.text == binding).let(_.meta).let(_.tpe)

    // A failed widening probe is not fatal: fall back to the precise type, which names no worse
    // than the old behaviour did.
    typeOf(t"__result").let: precise => ResultType(precise, typeOf(t"__base").or(precise))

  // The simple base type name of a type, lowercased at the first letter — e.g.
  // `scala.collection.immutable.List[scala.Int]` → `list`, `Foo is Addable by Bar` → `addable`,
  // `String { type Foo = Any }` → `string`. `Unset` when the base does not begin with a letter or
  // isn't a plain type name (function, tuple, intersection, literal types), so the caller falls
  // back to `resN`.
  //
  // This reads the type's STRUCTURE, not its rendering. Stenography builds a `Syntax` from the
  // compiler's `TypeRepr`, so every part of a type is already a distinct node with the name it
  // carries: `Designator#name` is the simple name outright. Picking it out of the rendered text
  // instead meant re-parsing Scala's type syntax out of a string, and — as the refinement case
  // showed — each construct that the parsing did not anticipate silently cost a binding its name.
  def baseName(syntax: Syntax): Optional[Text] =
    def base(syntax: Syntax): Optional[Text] = syntax match
      // An INFIX application is a type ALIAS, and an alias's own name is not the name of a type.
      // Soundness's `X is Y` expands to `Y { type Self = X }`, so the type it actually names is its
      // RIGHT operand; its companions (`Foo is Addable by Bar`, `Text is Encodable in Bytes`) each
      // qualify what is already to their left, so they step left and reach the same `is`.
      case Syntax.Application(Syntax.Simple(alias), List(first, second), true) =>
        if alias.name == t"is" then base(second) else base(first)

      // Decoration: type arguments, a structural refinement and a capture set each qualify a base
      // type without changing which type it is, so each is stepped through to what it decorates.
      case Syntax.Application(left, _, _)  => base(left)
      case Syntax.Structural(inner, _, _)  => base(inner)
      case Syntax.Capturing(inner, _)      => base(inner)
      case Syntax.Suffix(inner, _)         => base(inner)

      // A name, however it is reached. A `Value` is a SINGLETON (an object's type, `Foo.Bar.type`):
      // it names its binding after the object, not after the `type` suffix — which, being a
      // keyword, would otherwise mint `type2`, `type3`, ….
      case Syntax.Simple(designator)       => designator.name
      case Syntax.Value(designator)        => designator.name
      case Syntax.Selection(_, right)      => right
      case Syntax.Projection(_, name)      => name

      // Everything else — functions, tuples, intersections and unions, literal types — has no base
      // type name to take from it.
      case _                               => Unset

    base(syntax).let: name =>
      val simple: String = name.s

      if simple.length > 0 && simple.charAt(0).isLetter && simple.forall(identifierChar)
      then simple.tt.uncapitalize
      else Unset

  // A binding name for a new result: `base` if free, else `base2`, `base3`, … A candidate is
  // taken if it's a keyword or already resolves in the session scope (a prior binding or an
  // imported name) — reusing it would shadow, or make two same-scope wildcard imports ambiguous
  // on a later line. Resolution is checked by asking the compiler to complete the bare name.
  // NOTE: each `taken` check is a full compiler run; `evaluate` no longer uses this (see the
  // compile-free `Repl#freeBindingName`), so it remains only for external callers.
  def freeName(base: Text, context: List[Text])(using Highlight): Text =
    def taken(candidate: Text): Boolean =
      def completions = complete(context, candidate, candidate.length, Syntax.Imports.empty)
      allKeywords.has(candidate) || completions.exists(_.name == candidate)

    if !taken(base) then base else
      var n = 2
      while taken(t"$base${n.toString.tt}") do n += 1
      t"$base${n.toString.tt}"

  // The declaration keywords that can open a line which can NEVER be an expression, so `evaluate`
  // skips the try-as-expression compile and its result-type probe — two compiler runs that could
  // only fail at the parser. (`val`/`var`/`def`, possibly behind modifiers, are recognised by
  // `definitionKind` instead; a line opening with a MODIFIER alone still takes the expression-first
  // path, which remains correct, just unoptimised.)
  private val declarationKeywords: Set[Text] =
    Set(t"import", t"export", t"class", t"trait", t"object", t"enum", t"given", t"type", t"package")

  def neverExpression(line: Text): Boolean =
    definitionKind(line).present || {
      val first: Text = line.trim.keep(_.letter)
      declarationKeywords.has(first)
    }

  // Whether `code` is a single bare identifier — an existing name typed on its own, with no
  // operator, selection, application, or whitespace. Such a line is echoed under that very name
  // (see `evaluate`/`echoCode`) instead of being bound to a fresh, numbered result: it already
  // has a name, so there is no reason to mint another. Keywords — including the literals `true`,
  // `false` and `null` — are excluded, so those still take a type-derived name.
  def isBareIdentifier(code: Text): Boolean =
    val identifier: Text = code.trim

    identifier.head.lay(false)(!_.digit) &&
      identifier.all { char => identifierChar(char) || char == '$' } &&
      !allKeywords.has(identifier)

  // A `val`/`var`/`def` line's kind and the name it binds, past any leading modifiers — so the REPL
  // can show a definition's name/value/signature the way it shows an auto-named expression's.
  // `Unset` for anything else (imports, `given`/`type`/`class`, pattern `val (a, b) = …`, symbolic
  // operator names, plain statements), which then keep their current no-output behaviour.
  private val definitionModifiers: Set[Text] =
    Set(t"private", t"protected", t"final", t"lazy", t"override", t"inline", t"transparent",
        t"implicit", t"sealed", t"abstract", t"open")

  def definitionKind(line: Text): Optional[(Text, Text)] =
    def scan(rest: Text): Optional[(Text, Text)] =
      val word:  Text = rest.keep(!_.whitespace)
      val after: Text = rest.skip(word.length).skip(_.whitespace)

      if definitionModifiers.has(word) then scan(after)
      else if (word == t"val" || word == t"var" || word == t"def") && after.length > 0 then
        val name: Text = after.keep: char => identifierChar(char) || char == '$'
        if name.head.lay(true)(_.digit) then Unset else (word, name)
      else
        Unset

    scan(line.trim)

  // The index in `line` of the `def` body's `=` — the first `=` at bracket depth 0 that is not part
  // of `=>`, `==`, `<=`, `>=` or `!=` (so default-argument `=`s, inside parens, and a `Int =>
  // String` return type are all skipped). `-1` if there is none (an abstract `def`, not valid at
  // the REPL).
  private def defBodyEquals(line: Text): Int =
    def char(index: Int): Char = line.at(Ordinal.zerary(index)).or(' ')

    var depth: Int = 0
    var i: Int = 0
    var found: Int = -1

    while found < 0 && i < line.length do
      char(i) match
        case '(' | '[' | '{' => depth += 1
        case ')' | ']' | '}' => depth -= 1

        case '=' if depth == 0 =>
          val prev = char(i - 1)
          val next = char(i + 1)

          if next != '>' && next != '=' && prev != '<' && prev != '>' && prev != '!' && prev != '='
          then found = i

        case _ => ()

      i += 1

    found

  // A `def`'s header — everything up to (not including) its body `=`, trimmed — e.g. `def f(a:
  // Int): String`. Used to display the signature without invoking the method.
  private def defHeader(line: Text): Text =
    val equals = defBodyEquals(line)
    (if equals < 0 then line else line.keep(equals)).trim

  // Whether a `def` header annotates its return type: a `:` at bracket depth 0 (a parameter's `:`
  // is inside `(…)`, a type-parameter bound's inside `[…]`, so only the return-type colon is at
  // depth 0).
  private def annotatesReturnType(header: Text): Boolean =
    val (found, _) = header.fuse((false, 0)):
      val (found, depth) = state

      if found then state else next match
        case '(' | '[' | '{'   => (false, depth + 1)
        case ')' | ']' | '}'   => (false, depth - 1)
        case ':' if depth == 0 => (true, depth)
        case _                 => state

    found

  // Applies `name` to a `???` for each parameter its header declares (`f(???, ???)(using ???)`), so
  // typechecking `{ <def>; <application> }` yields the method's return type — used to infer an
  // omitted return type without invoking the method (`???` is `Nothing`, so it conforms
  // everywhere). Nullary `def`s (no parameter list) apply to nothing.
  private def defApplication(header: Text, name: Text): Text =
    // Each top-level `(…)` group's contents, in order.
    def groups(text: Text): List[Text] =
      val (found, _, _) = text.fuse((Nil: List[Text], t"", 0)):
        val (found, current, depth) = state

        next match
          case '(' =>
            if depth == 0 then (found, current, 1) else (found, t"$current(", depth + 1)

          case ')' =>
            if depth == 1 then (List(current) + found, t"", 0) else (found, t"$current)", depth - 1)

          case char =>
            if depth > 0 then (found, t"$current$char", depth) else (found, current, depth)

      found.reverse

    // The number of top-level (comma-separated) parameters in one clause's contents.
    def params(clause: Text): Int =
      if clause.blank then 0 else
        val (commas, _) = clause.fuse((0, 0)):
          val (commas, depth) = state

          next match
            case '(' | '[' | '{'   => (commas, depth + 1)
            case ')' | ']' | '}'   => (commas, depth - 1)
            case ',' if depth == 0 => (commas + 1, depth)
            case _                 => state

        commas + 1

    val clauses: List[Text] = groups(header)

    val applied: Text =
      clauses
      . map: (clause: Text) =>
          val contextual: Boolean =
            clause.trim.starts(t"using ") || clause.trim.starts(t"implicit ")

          val prefix: Text = if contextual then t"using " else t""
          val holes:  Text = List.fill(params(clause))(t"???").join(t", ")
          t"($prefix$holes)"

      . join

    t"$name$applied"

  // A `def`'s displayed signature: its header, plus the inferred return type when the source omits
  // one (`def f(a: Int) = a` → `def f(a: Int): Int`). Inference typechecks the def applied to
  // `???`s; if that fails (an unusual signature), the header is shown without a return type.
  def defSignature(line: Text, name: Text, context: List[Text], imports: Syntax.Imports)
    ( using Highlight )
  :   Text =

    val header: Text = defHeader(line)

    if annotatesReturnType(header) then header else
      val probe: Text = t"{ $line\n${defApplication(header, name)} }"

      safely(resultType(context, probe)).let(_.precise.text(using imports)) match
        case tpe: Text => t"$header: $tpe"
        case _         => header

  object Prelude:
    val empty: Prelude = Prelude(Nil, Nil)

  // Declarations lifted from an inline binding block to seed the REPL context:
  // `imports` are re-injected into every line; `seedTasty` is a TASTy-pickled
  // block of the lifted definitions and binding accessors (carried as data from
  // macro-expansion time), recompiled once into a seed object with full type
  // fidelity.
  case class Prelude(imports: List[String], seedTasty: List[String])

  // How a result value is rendered for display. `Inspect` (the default, `--basic` and the REST
  // API) uses spectacular's `Inspectable` to produce teletype text; `Exhibit` uses Pyrocosm's
  // `Presentable` cascade to produce the model's blocks, for either medium, with `ansi` saying
  // whether captured output may carry ANSI sequences (yes for a terminal, no for a web page).
  // Both render INSIDE the compiled wrapper (where the value's static type is known) and stash
  // the resulting `Text` via `ReplBridge`, so the choice only changes the rendering call emitted
  // into the wrapper.
  enum Rendering:
    case Inspect
    case Exhibit(ansi: Boolean)

  // ── Missing-given advice ─────────────────────────────────────────────────────────────────────
  // Soundness's missing-given advice is a catch-all implicit, `soundness.explainMissingContext`,
  // which a line reaches through `import soundness.*` — and which, as a candidate for every
  // implicit search that fails, runs its (slow) explanation macro each time, in lines that go on
  // to compile as much as in those that do not. So the session's wildcard imports of `soundness`
  // are re-injected with that one member excluded (`unadvised`), in every compile and probe but
  // the one that seeks the advice (`advised`, its inverse), for a line already known to need it.
  // Excluded rather than shadowed: Scala 3 does not hold shadowing against an implicit.
  private val unadvisedSelector: Text = t"explainMissingContext as _, "

  // The developer switches: escape hatches for A/B-ing one way of working against another (`make
  // bench`), each an environment variable which is set, and not empty. `cold` (`FLAME_COLD`)
  // compiles each line with a compiler of its own, as every line once was, in place of the warm
  // session; `coldProbes` (`FLAME_COLD_PROBES`) does the same for the probes typed in the warm
  // session; `eagerAdvice` (`FLAME_EAGER_ADVICE`) seeks the missing-given advice in every
  // compile, as it used to be; and `unprimed` (`FLAME_NOPRIME`, or `FLAME_COLD`) leaves a session
  // unprimed.
  //
  // They are read from the environment of the INVOCATION which starts a server (`Switches.of`),
  // and are that server's sessions' from then on: the daemon's own environment is that of whoever
  // happened to start it, and says nothing of what this command was asked. A REPL nobody gave
  // any (a benchmark's, one embedded in a program, the web front-end's) takes the process's own,
  // which for the first two is the invocation's.
  object Switches:
    // The variables, for a client to hand on to the server it starts.
    val variables: List[Text] =
      List(t"FLAME_COLD", t"FLAME_COLD_PROBES", t"FLAME_EAGER_ADVICE", t"FLAME_NOPRIME")

    def of(environment: Environment): Switches =
      def on(name: Text): Boolean = environment.variable(name).let(_ != t"").or(false)

      Switches
        ( cold        = on(t"FLAME_COLD"),
          coldProbes  = on(t"FLAME_COLD_PROBES"),
          eagerAdvice = on(t"FLAME_EAGER_ADVICE"),
          unprimed    = on(t"FLAME_NOPRIME") || on(t"FLAME_COLD") )

    lazy val process: Switches =
      import environments.javaBaseEnvironment
      of(summon[Environment])

  case class Switches
    ( cold:        Boolean = false,
      coldProbes:  Boolean = false,
      eagerAdvice: Boolean = false,
      unprimed:    Boolean = false )

  def unadvised(statement: Text, eagerAdvice: Boolean = Switches.process.eagerAdvice): Text =
    val clause: Text = statement.trim.chomp(t"import ").trim.chomp(t"_root_.")
    val wildcard: Boolean = clause == t"soundness.*" || clause == t"soundness._"

    val selective: Boolean =
      clause.starts(t"soundness.{") && clause.contains(t"*") && !clause.contains(unadvisedSelector)

    val selectors: Text = clause.skip(t"soundness.{".length)

    if eagerAdvice then statement
    else if wildcard then t"import soundness.{$unadvisedSelector*}"
    else if selective then t"import soundness.{$unadvisedSelector$selectors"
    else statement

  // Whether a wrapper compiled from `code` may have members that reflection on its class would
  // not find, or that a later line would use without naming: a given or an implicit, a type alias
  // or an opaque type, an inline method, or an export (which may be of types). Judged by the
  // words in it, so a string or a comment that has one counts too, and costs only an import.
  private val unreflectedWords: java.util.regex.Pattern =
    java.util.regex.Pattern.compile:
      "\\b(given|implicit|type|opaque|inline|transparent|export)\\b"
    . nn

  // Deletes the directory at `path` and everything in it, if it is there; what cannot be deleted
  // is left.
  def discard(path: Text): Unit =
    def recur(file: java.io.File): Unit =
      val children: scala.Array[java.io.File | Null] | Null = file.listFiles

      if children != null then
        var index: Int = 0

        while index < children.length do
          val child: java.io.File | Null = children(index)
          if child != null then recur(child)
          index += 1

      file.delete()

    try recur(java.io.File(path.s)) catch case _: Throwable => ()

  def unreflected(code: Text): Boolean = unreflectedWords.matcher(code.s).nn.find()

  def advised(statement: Text): Text = statement.sub(unadvisedSelector, t"")

  // The compiler flag for semantic diagnostics (see `effectiveScalac`), which completion drops.
  val semanticDiagnostics: Text = t"-Zsemantic-diagnostics"

  // A value handed from one thread to another that then waits for it.
  private final class Cell[value](@volatile var value: value)

  // How long, in nanoseconds, a line that has been interrupted is given to end before it is left
  // behind.
  val grace: Long = 2000000000L

  // What a line that was interrupted (`Repl#interrupt`) "threw": `running` if its thread took no
  // notice and was left behind, still running.
  class Interrupted(val running: Boolean)
  extends Exception(if running then messages.interruptedRunning.s else messages.interrupted.s)

  // Whether a failed compile failed for want of a given, which is what the advice is about.
  def missingGiven(notices: List[Notice]): Boolean = notices.exists: (notice: Notice) =>
    notice.importance == Compiler.Importance.Error
    && notice.message.contains(t"No given instance of type")

  // ── Priming ──────────────────────────────────────────────────────────────────────────────────
  // The lines a scratch session runs, once per JVM, before anybody's first line (see
  // `Repl#prime`), each with its share (of 100) of the time they take in a JVM that has compiled
  // nothing — measured with `flame.firstLine` (`make bench`). Between them they take the paths a
  // first line otherwise pays for: the compiler and its symbol table, a result and its type, a
  // lambda and a collection, a diagnostic, a stack trace, and Soundness's own macros.
  private val primingLines: List[(Text, Int)] =
    List
      ( (t"1 + 1", 11),
        (t"List(1, 2, 3).map(_ + 1)", 21),
        (t"val wrong: Int = \"\"", 20),
        (t"sys.error(\"\")", 2),
        (t"/set experimental", 0),
        (t"import soundness.*", 2),
        (t"t\"\"", 16) )

  // The share of the session's own compiler (see `Repl#primeSession`), which comes first.
  private val primingSession: Int = 28
  private val primingTotal: Int = 100

  // Claimed by the first session to prime: the scratch session's work is the JVM's, not a
  // session's, so it is done once.
  private val jvmPrimed: juc.atomic.AtomicBoolean = juc.atomic.AtomicBoolean(false)

  def make[version <: Scalac.Versions]
    ( prelude:  Repl.Prelude,
      render:   Repl.Rendering = Repl.Rendering.Inspect,
      switches: Repl.Switches  = Repl.Switches.process )
    ( using Scalac[version, Toolchain.Universe.Classfile], Classloader, TemporaryDirectory )
  :   Repl[version] =

    new Repl[version](prelude = prelude, render = render, switches = switches)

  inline def apply[version <: Scalac.Versions](inline body: Unit = ())
    ( using scalac:      Scalac[version, Toolchain.Universe.Classfile],
            classloader: Classloader,
            temporary:   TemporaryDirectory )
  :   Repl[version] =

    ${ReplMacro.bound[version]('body, 'scalac, 'classloader, 'temporary)}

class Repl[version <: Scalac.Versions]
  ( layout:   Repl.Layout    = Repl.Layout.Standard(),
    prelude:  Repl.Prelude   = Repl.Prelude.empty,
    render:   Repl.Rendering = Repl.Rendering.Inspect,
    switches: Repl.Switches  = Repl.Switches.process )
  ( using scalac:      Scalac[version, Toolchain.Universe.Classfile],
          classloader: Classloader,
          temporary:   TemporaryDirectory ):

  import Repl.Outcome
  import Repl.Kind

  val session: Long = ReplBridge.freshSession()

  // The compiler is the one in Flame's own classloader, as it was before anthology could give it
  // a classloader of its own (Soundness 0.84.0): a warm session has a front end, which probes
  // type in (see `Warm#inspect`), only when its compiler is shared, and a line's macros are found
  // as they always were.
  private given loading: Scalac.Loading = Scalac.Loading.Shared

  // Serializes `interpret` across connections: the shared `Scalac` compiler is
  // not reentrant and the REPL's state is mutable.
  private val mutex: Mutex = Mutex()

  // Completions arrive with every keystroke and each costs a compile under `mutex`, so a burst
  // would queue behind the first and a submitted line behind them all. Each completion takes a
  // ticket, and one that is no longer the latest when its turn comes answers with nothing (the
  // front-ends discard a stale reply by generation anyway), so a burst costs one compile; and a
  // completion stands aside while a submission is pending, so a line never waits on a probe.
  private val completionTickets: juc.atomic.AtomicLong = juc.atomic.AtomicLong(0)
  private val pendingSubmissions: juc.atomic.AtomicInteger = juc.atomic.AtomicInteger(0)

  // Caches the full member list for each `expr.` base completed on the current line, so the
  // live suggestion and Tab completion filter it instead of recompiling per keystroke. The
  // type of `expr` is fixed within a line, so the cache holds until the next submission,
  // which clears it. Filled under `mutex`, in place; the table's own lock makes the submit-time
  // clear visible without re-entering the mutex.
  private val completionCache: Registry.Shared[Text, List[Repl.CompletionItem]] =
    Registry.Shared()

  // Semantic diagnostics (`-Zsemantic-diagnostics`): a shared `delicious.Reifier` unpickles the
  // TASTy embedded in error messages so their types re-render through stenography, and resolves the
  // exports of the session's wildcard imports (`semanticImports`). It embeds a compiler, so it is
  // EXPENSIVE — built lazily, the first time a type is rendered or a diagnostic carries semantic
  // markup, and dropped when `/classload` changes the classpath (so a newly-loaded library's types
  // reify too).
  @volatile
  @scala.caps.unsafe.untrackedCaptures
  private var reifierCache: Optional[delicious.Reifier] = Unset

  // The session's `Syntax.Imports` (`semanticImports`), memoised against everything its
  // textual build reads — the prelude's and the user's imports, and the wrapper objects — because
  // resolving the exports of each wildcard scope through the reifier completes every declaration
  // of that scope (several hundred `$package` classes for `soundness`) the first time. Dropped with
  // `reifierCache` on `/classload`, since the exports resolve against the classpath. Kept with
  // what it was built from, apart: `index`, `imports` and `history` as they were (the prelude's
  // imports never change), which are compared as they stand rather than gathered into one list
  // for every type that is rendered.
  @volatile
  @scala.caps.unsafe.untrackedCaptures
  private var importsCache: Optional[(Int, List[Text], Sequence[Text], Syntax.Imports)] = Unset

  // What the reifier resolved the wildcard imports' exports to, under the import statements they
  // were resolved for: the key of `importsCache` changes with every line, since each adds a
  // wrapper, but the exports change only when an import is added or removed (or the classpath
  // grows), and resolving them is the costly part of rebuilding the `Imports`.
  @scala.caps.unsafe.untrackedCaptures
  private var exportsCache: Optional[(List[Text], Syntax.Imports)] = Unset

  // Serialises EVERY use of the reifier: its construction, the export resolution that builds
  // `semanticImports`, and the unpickling of a diagnostic's types (`SemanticRender.render`). The
  // reifier holds ONE dotc context, and dotc's symbol table is single-threaded — yet the socket
  // server handles each request in its own strand, so a submission's diagnostic rendering and a
  // completion's signature rendering (both of which build `semanticImports` on first use, outside
  // the compiler mutex) could enter the reifier at once. They did: two threads completing the same
  // package scope concurrently corrupted a scope's hash chain, and a `lookupEntry` then walked it
  // forever — a session that "hung on `Out`" with a thread at 100% CPU allocating nothing. The
  // monitor is reentrant, so `renderDiagnostics` may take it and then call `semanticImports`.
  private val reifierLock: Mutex = Mutex()

  @scala.caps.unsafe.untrackedCaptures
  private var index: Int = 0

  @scala.caps.unsafe.untrackedCaptures
  private var result: Int = 0

  // The wrapper objects of the lines so far, oldest first: a sequence, so that a line is added
  // at its end without the rest being copied. Written under `mutex` and read, by `scopeAt` and
  // `semanticImports`, without it.
  @volatile
  @scala.caps.unsafe.untrackedCaptures
  private var history: Sequence[Text] = Sequence()

  @scala.caps.unsafe.untrackedCaptures
  private var seeded: Boolean = false

  // Each wrapper object's exported member names (decoded), captured by reflection right
  // after its compilation. Needed to let a later definition SHADOW an earlier one of the
  // same name: all the history imports sit in a single scope, where two wildcard imports
  // both binding `x` make every use of `x` ambiguous — so each earlier wrapper's import
  // must exclude the names that a later wrapper re-defines (see `historyImports`). A table
  // written in place, behind a lock of its own: a wrapper is filed without those before it being
  // copied, and a reader outside `mutex` sees it filed or not, never half-filed.
  private val historyMembers: Registry.Shared[Text, Set[Text]] = Registry.Shared()

  // Every name some wrapper exports: what `freeBindingName` may not reuse. Each wrapper's are
  // added as it is filed, and none is ever taken away, as none is from `historyMembers`.
  private val historyBound: Registry.Shared[Text, Boolean] = Registry.Shared()

  // The wrappers whose members reflection cannot be trusted to have named in full, and which every
  // line therefore imports whether or not it mentions one of them (see `historyImports`): one
  // whose line may define a given, which is used without being named, or a type alias or an inline
  // method, which leave no trace in bytecode (`Repl.unreflected`); one compiled from something
  // other than a line; and one whose reflection failed.
  private val historyOpaque: Registry.Shared[Text, Boolean] = Registry.Shared()

  // The history imports of the line being evaluated, which every compile of it uses, and whether
  // a compile of it that fails for want of a given should have advice sought on it; both set by
  // `evaluate`, and so only ever touched under `mutex`. `Unset` outside a line's evaluation, when
  // a compile imports the whole history.
  @scala.caps.unsafe.untrackedCaptures
  private var lineImports: Optional[List[Text]] = Unset

  @scala.caps.unsafe.untrackedCaptures
  private var advisable: Boolean = true

  // The user's persistent imports. An `import` statement creates no member, so — unlike
  // the `val`/`def`/`class` definitions that later lines see through the history imports
  // — it would vanish after its own line. We accumulate the imports each line introduces
  // and re-inject them into every subsequent line, exactly as the prelude's imports are.
  @scala.caps.unsafe.untrackedCaptures
  private var imports: List[Text] = Nil

  // The settings the user has switched on with `/set <name>` or `/language <name>`; each
  // contributes its scalac flag to every later line's compile (see `effectiveScalac`). Holds
  // setting NAMES (keys into `Repl.settings`), not the flags themselves.
  @scala.caps.unsafe.untrackedCaptures
  private var enabledSettings: Set[Text] = Set()

  // JARs and directories the user has added with `/classload`. They are appended to every
  // subsequent line's COMPILE classpath (`classpath`, so a later line can `import` from them) and
  // pushed onto the RUN-time classloader's URLs (`replLoader`, so the loaded code can use them).
  @scala.caps.unsafe.untrackedCaptures
  private var extraEntries: Sequence[Classpath.Entry.Directory | Classpath.Entry.Jar] =
    Sequence()

  // Async mode (`/set async`): when on, a front-end evaluates each submission on a background
  // worker, acknowledging with a placeholder and delivering the real result out-of-band once it is
  // ready, so a slow computation never blocks the editor. A plain per-session boolean (not a
  // compiler flag).
  @scala.caps.unsafe.untrackedCaptures
  private var asyncMode: Boolean = false

  def asyncEnabled: Boolean = asyncMode

  private val out: Path on Linux =
    unsafely(temporaryDirectory/Uuid()(using capricious.Random.secure))

  locally(unsafely(mute[Io.Event](out.create[Directory]())))

  // The run-time classloader over `out` (where each line's wrapper `.class` files land) plus any
  // JARs or directories added with `/classload`. It is a `URLClassLoader` SUBCLASS so `/classload`
  // can append a URL through the protected `addURL` directly — no reflection and no `--add-opens`,
  // and, crucially, the SAME loader instance keeps every already-loaded wrapper (and its session
  // state) intact while making the new classes visible.
  //
  // Delegation is child-first ONLY for what this session compiled — a class whose file is in
  // `out` — so a freshly-compiled wrapper outranks a same-named class on the parent; everything
  // else is parent-first, the JDK's own order, which then falls through to the `/classload`
  // entries for a class the parent cannot see. That mirrors the compile classpath's policy
  // (`classpath`, below: the base classpath first, an added entry only supplements it), and it
  // matters: a `/classload`ed fat jar re-bundling the scala library or Soundness would otherwise
  // DEFINE second copies of classes the parent had already resolved for earlier lines, and the
  // JVM refuses the mix with `LinkageError: loader constraint violation`. `findLoadedClass` is
  // consulted first, under the class-loading lock, as hellenism's delegating loader does:
  // without it a second request for a class already defined here reaches `defineClass` again.
  // The loader is not registered parallel-capable (`registerAsParallelCapable` registers its
  // CALLER, which from Scala would be the companion), so the lock is the loader itself — what the
  // default `loadClass` locks on too.
  private def outUrl = Classpath.Entry.Directory(out.encode).javaUrl

  private class ReplLoader(parent: ClassLoader)
  extends jn.URLClassLoader(scala.Array[jn.URL | Null](outUrl), parent):
    // Whether this session compiled `name`: its classfile is in `out`. Nested, anonymous and
    // lambda classes are `$`-mangled flat files there too, so one test covers all a line yields.
    private def compiledHere(name: String): Boolean =
      ji.File(out.encode.s, name.replace('.', '/').nn+".class").isFile

    override def loadClass(name: String | Null, resolve: Boolean): Class[?] | Null =
      getClassLoadingLock(name).nn.synchronized:
        val loaded: Class[?] | Null = findLoadedClass(name)

        if loaded != null then
          if resolve then resolveClass(loaded)
          loaded
        else if compiledHere(name.nn) then
          findClass(name)
        else
          super.loadClass(name, resolve)

    def append(url: jn.URL): Unit = addURL(url)

  private lazy val replLoader: ReplLoader = ReplLoader(classloader.java)
  private lazy val loader: Classloader = new Classloader(replLoader)

  // The decoded member names a wrapper object exports, read by reflection WITHOUT
  // initializing the class (the body — the user's code — must run only once, at the
  // line's own evaluation). Synthetic members (`MODULE$`, lambdas — anything with `$`
  // left in its decoded name — and the module class's `writeReplace`) are dropped. A
  // nested `object Foo` is the inner class `Foo$`: since Scala 3.10 it has no accessor
  // method on the module class and is listed on the MIRROR class (`rs$line$N`), so the
  // inner classes of both are read and a module class's name is taken without its `$`. A
  // bare `type` alias leaves no trace in bytecode, so a re-defined alias cannot be shadowed
  // this way — an accepted limitation.
  private def wrapperMembers(name: Text): Optional[Set[Text]] =
    try
      // Java reflection hands back a nullable JVM array, so each element is read by index
      // rather than traversed.
      def names[member](array: scala.Array[member | Null] | Null)(name: member => Text)
      :   List[Text] =

        val elements = array.nn
        List.range(0, elements.length).map: index => name(elements(index).nn)

      def unmodule(simple: Text): Text =
        if simple.s.endsWith("$") then simple.s.dropRight(1).tt else simple

      val cls     = Class.forName(t"$name$$".s, false, replLoader).nn
      val mirror  = try Class.forName(name.s, false, replLoader).nn catch case _: Throwable => cls
      val methods = names(cls.getDeclaredMethods)(_.getName.nn.tt)
      val fields  = names(cls.getDeclaredFields)(_.getName.nn.tt)
      val inner   = names(cls.getDeclaredClasses)(_.getSimpleName.nn.tt)
      val classes = (inner + names(mirror.getDeclaredClasses)(_.getSimpleName.nn.tt)).map(unmodule)

      // `NameTransformer` is the compiler's own mangling, so undoing it is the compiler's job;
      // there is no Soundness equivalent.
      (methods + fields + classes)
        .map: each => scala.reflect.NameTransformer.decode(each.s).tt
        .filter: each => !each.contains(t"$$") && each != t"writeReplace"
        .to[Set]

    catch case _: Throwable => Unset

  // Adds the wrapper `name`, just compiled from `code` (or from something that is not a line), to
  // the history. Its members are filed before its name is: `scopeAt` reads both without `mutex`,
  // and a wrapper in the history without its members would be one a line that needs it could
  // leave out.
  private def record(name: Text, code: Optional[Text]): Unit =
    val members: Optional[Set[Text]] = wrapperMembers(name)
    val exported: Set[Text] = members.or(Set())
    historyMembers(_.put(name, exported))
    historyBound { bound => exported.each { (member: Text) => bound.put(member, true) } }

    if members.absent || code.lay(true)(Repl.unreflected)
    then historyOpaque(_.put(name, true))

    history = history :+ name

  // A binding name for a new result: `base` if free, else `base2`, `base3`, … A candidate is taken
  // if it is a keyword or a name a prior wrapper (or the prelude seed) already binds — reusing one
  // would shadow it confusingly. Checked against `historyMembers` (each wrapper's reflected
  // exports), so — unlike the compiler-completion probe `Repl.freeName` runs — it costs NO compiler
  // run, and none that grows with the session: the names are kept as they are filed
  // (`historyBound`). A name bound only by an IMPORT is deliberately reusable: the new binding
  // shadows it (standard REPL behaviour), exactly as `historyImports`' exclusions arrange between
  // wrappers.
  private def freeBindingName(base: Text): Text =
    def taken(candidate: Text): Boolean =
      Repl.allKeywords.has(candidate) || historyBound(_.holds(candidate))

    if !taken(base) then base else
      var n = 2
      while taken(t"$base${n.toString.tt}") do n += 1
      t"$base${n.toString.tt}"

  // The import statements exposing the prior wrapper objects' members (and givens) to
  // the next line. They all sit in ONE scope, where two wildcard imports both binding
  // `x` make every use of `x` ambiguous — so, to let a later definition SHADOW an
  // earlier one of the same name (standard REPL behaviour), each earlier wrapper's
  // import excludes every member that a later wrapper re-defines, leaving exactly one
  // binding per name.
  //
  // Built from the latest wrapper back, carrying the names bound so far: every line asks for these
  // several times, and each multi-line keystroke once, so the cost must stay linear in the
  // session's length rather than gathering, for each wrapper, the members of all those after it.
  //
  // Given the text of a line, only the wrappers that line could need are imported: those with a
  // member, not re-defined since, whose name appears somewhere in the text, and those whose
  // members are not all known (`historyOpaque`). Every import is typed afresh in each compile, its
  // wrapper's name looked up through all the imports before it, and every name in the line is
  // then looked up through all of them — so a line that imported the whole history cost more
  // with every line before it, which is most of what made a long session slow. That a name
  // appears in the text is a generous test (it may be part of a longer name, or in a string), and
  // errs only by importing a wrapper that was not needed; `evaluate` guards the other way, by
  // trying a line it would reject again with the whole history.
  private def historyImports(text: Optional[Text] = Unset): List[Text] = narrowedImports(text)(0)

  // The same, with whether any wrapper was left out: whether there is a whole history left to
  // try. The history is read first, and each wrapper's members as it is come to: a wrapper is
  // filed before it is added to the history (see `record`), so one that is found there has them.
  private def narrowedImports(text: Optional[Text]): (List[Text], Boolean) =
    var later: Set[Text] = Set()
    var statements: List[Text] = Nil
    var narrowed: Boolean = false

    history.reverse.each: (name: Text) =>
      val exported: Set[Text] = historyMembers(_.lookup(name, Set()))
      val hidden: List[Text] = exported.intersect(later).to[List].order(_.s)

      val needed: Boolean = text.lay(true): text =>
        historyOpaque(_.holds(name)) || exported.to[List].exists: (member: Text) =>
          !later.has(member) && text.contains(member)

      if needed then
        val statement: Text =
          if hidden.nil then t"import $name.{given, *}"
          else
            val exclusions = hidden.map { (member: Text) => t"`$member` as _" }.join(t", ")
            t"import $name.{$exclusions, given, *}"

        statements = statement :: statements
      else
        narrowed = true

      later = later + exported

    (statements, narrowed)

  // The compile classpath must come from the *same* loader the wrapper objects
  // are run against (`classloader`, below), not from `classloaders.threadContext`:
  // `interpret` may run on a background worker thread (the TCP accept loop) whose
  // thread-context loader differs from the REPL's, which would compile against one
  // copy of the soundness classes and run against another — a loader-constraint
  // violation.
  private def classpath(using System): LocalClasspath =
    val entries = Classpath.Directory(out) :: (classloader.classpath.match
      case classpath: LocalClasspath => classpath.entries

      case _ =>
        unsafely(System.properties.java.`class`.path().as[LocalClasspath]).entries)

    // The `/classload` entries come last, so the base classpath (the scala library, soundness, …)
    // always resolves first and an added JAR only supplements it.
    LocalClasspath((entries + extraEntries.to[List])*)

  // The shared reifier for semantic diagnostics, built lazily against the current classpath (its
  // types resolve there). `reifierCache` is cleared by `/classload`, so the next diagnostic
  // rebuilds it with the enlarged classpath.
  private def semanticReifier(using System): delicious.Reifier = reifierLock:
    reifierCache.or:
      val created = delicious.Reifier(classpath)
      reifierCache = created
      created

  // The stenography `Imports` a rendered type is abbreviated against — so a type in an error
  // message reads the way the user would WRITE it (`Int`, not `scala.Int`; `ListBuffer`, not
  // `scala.collection.mutable.ListBuffer`). A WILDCARD import (`import p.*`) puts the prefix `p` in
  // `designators`, so any `p.Foo` shows as `Foo`; a SPECIFIC import (`import p.Foo`) puts `p#Foo`
  // in `direct`, so exactly that type shows as `Foo`. The always-in-scope compiler imports
  // (`scala`, `java.lang`, `scala.Predef`, `scala.collection.immutable`) and the REPL's own wrapper
  // objects (so a user-defined type shows unqualified) are seeded too. Every user-facing rendering
  // of a type goes through these: the result line, a `def`'s signature, completion signatures and
  // diagnostics.
  //
  // The import statements alone cannot say what a wildcard-imported scope EXPORTS, and Soundness's
  // preludes are made of exports: `soundness.Json` is `export jacinta.Json`, so the type the
  // compiler names is `jacinta.Json`, which no `soundness` prefix shortens. The reifier resolves
  // the exports of every wildcard scope against the session classpath (`Reifier#imports`, Soundness
  // #1959), adding each export's target to `direct`, so `Json` reads as `Json` under `import
  // soundness.*` too.
  private def semanticImports(using System): Syntax.Imports = reifierLock:
    // What the build reads, as it stands now. Each is an immutable value, replaced whole when it
    // changes, so the cached `Imports` are current exactly when all three are what they were
    // built from; and comparing them costs nothing that grows with the session unless one has
    // been replaced by its equal, since each is compared with itself first, and the sequences'
    // lengths before their elements.
    val line: Int = index
    val imported: List[Text] = imports
    val wrappers: Sequence[Text] = history

    def rebuild: Syntax.Imports =
      val built = buildSemanticImports
      importsCache = (line, imported, wrappers, built)
      built

    importsCache.lay(rebuild): (line0, imported0, wrappers0, cached) =>
      if line0 == line && wrappers0 == wrappers && imported0 == imported then cached else rebuild

  private def buildSemanticImports(using System): Syntax.Imports =
    import Syntax.Designator
    // `Syntax.Imports` holds stdlib sets, so these are `sci.Set`, not the prelude's opaque
    // `Set` — the seam is explicit since `scala` left `-Yimports`.
    var designators: sci.Set[Designator] = sci.Set()
    var direct:      sci.Set[Designator] = sci.Set()

    // The scopes whose `export`s are resolved through the reifier: ONLY the user's (and the
    // prelude's) wildcard imports, one plain designator per prefix. The compiler's implicit imports
    // (`scala`, `java.lang`, …) and the empty-package wrappers export nothing worth finding, and
    // resolving them means completing every class in those packages from the classpath — and every
    // node-shape variant seeded into `designators` for matching would have resolved the same
    // package again. `exports` builds its lookup path from the names alone, so one shape is enough.
    var exportable:  sci.Set[Designator] = sci.Set()

    // A `Designator` node is either a TERM (an object or a package) or a TYPE (a class or a trait),
    // and `has` is an exact match — but a prefix's TEXT does not say which shape each of its nodes
    // takes, and the sources disagree: `Designator.apply` builds every node as a term, while a
    // prefix reified from pickled TASTy may carry type nodes (a package's own type does, which is
    // why `<root>.<empty>` as a term never matched the reifier's `<root>.<empty>` with a type
    // node). So seed EVERY shape combination of the prefix's nodes — 2^(n-1) for n segments, a
    // handful for the 2–4 segment prefixes involved. (The same wrinkle `directType` handles below
    // for a specific import.)
    def wildcard(prefix: Text): Unit =
      if prefix != t"" then prefix.cut(t".") match
        case first :: rest =>
          val nodes: List[Designator] =
            rest.fuse(List[Designator](Designator.top(first))):
              val parents: List[Designator] = state

              parents.flatMap: (parent: Designator) =>
                List(Designator.term(parent, next), Designator.member(parent, next))

          designators ++= nodes.stdlib

        case _ => ()

    def directType(full: Text): Unit =
      // `hasDirect` is an EXACT `Designator` match. A reified type is a `Designator.Type` (its
      // final node is a class/trait/type), but `Designator.apply` always builds the final node as a
      // `Term` — so the two never match unless we construct the `Type` node ourselves. Seed both
      // the `Type` shape (a class/trait/type — the usual case) and the `Term` shape (an object
      // member) so either matches.
      val dot = full.pinpoint(_ == '.', bidi = Rtl).let(_.n0).or(-1)

      if dot < 0 then direct += Designator(full)
      else
        val parent: Designator = Designator(full.keep(dot))
        val name:   Text       = full.skip(dot + 1)
        direct += Designator.member(parent, name)
        direct += Designator.term(parent, name)

    List(t"scala", t"java.lang", t"scala.Predef", t"scala.collection.immutable").each(wildcard)

    // The wrapper objects are top-level in the EMPTY package, so the compiler spells a
    // session-defined type `<empty>.rs$line$3.Foo` — two prefixes that are pure session bookkeeping
    // and that the user never writes. Both are elided by the same mechanism as any other in-scope
    // prefix: each wrapper's members ARE wildcard-imported into every line (`historyImports`), so
    // seeding the wrapper as a wildcard prefix is exactly the truth about the scope. It must be
    // seeded AS THE COMPILER SPELLS IT, empty package included — a bare `rs$line$3` is a different
    // `Designator` and never matched, which is why the prefix used to leak. Seeding the empty
    // package itself covers any other top-level name. Abbreviation is structural, so it composes at
    // any depth: `Foo`, `Foo.Bar.type`, `List[Foo.Bar.type]`. The wrapper CURRENTLY being compiled
    // is seeded too — a diagnostic from that line names the types the line itself defines.
    //
    // Every spelling of that root is seeded, because the sources of a rendered type disagree about
    // it. A type read from a typechecked highlight (the result line, a `def`'s signature) roots at
    // the empty package — `<empty>.rs$line$3.Foo` — while one reified from a diagnostic's pickled
    // TASTy roots one level higher, at `<root>.<empty>.rs$line$3.Foo`. And the reified spelling of
    // the empty package is TRUNCATED to `<empty`: stenography drops the last character of a
    // `Module`-flagged name to turn a module class's `Foo$` into `Foo`, and the empty package is
    // flagged a module but named `<empty>`, so it loses its `>`. None of these are namespaces the
    // user can write, so all of them are elided; listing the spellings costs nothing and needs no
    // upstream change. The roots themselves, so a name defined directly in the empty package
    // abbreviates as well …
    List(t"<root>", t"<empty>", t"<empty", t"<root>.<empty>", t"<root>.<empty").each(wildcard)

    // … and every wrapper object beneath each of them.
    val roots: List[Text] =
      List(t"", t"<empty>.", t"<empty.", t"<root>.<empty>.", t"<root>.<empty.")

    (history :+ layout.objectName(index)).each: (wrapper: Text) =>
      roots.each: (root: Text) => wildcard(t"$root$wrapper")

    (prelude.imports.map(_.tt) + imports).each: (statement: Text) =>
      val body: Text = statement.trim.skip(t"import ".length).trim

      if body.ends(t".*") then
        val prefix: Text = body.chomp(t".*", Rtl)
        wildcard(prefix)
        exportable += Designator(prefix)
      else if body.contains(t"{") then
        val prefix: Text = body.cut(t"{").head.trim.chomp(t".", Rtl)

        body.cut(t"{").last.cut(t"}").head.cut(t",").map(_.trim).filter(_ != t"").each: selector =>
          if selector == t"*" || selector == t"given" then
            wildcard(prefix)
            exportable += Designator(prefix)
          else
            // A renamed import (`Foo => Bar`) keeps `Foo`.
            val name: Text = selector.cut(t"=>").head.trim
            if name != t"" then directType(t"$prefix.$name")
      else
        directType(body)

    // Resolve the exports of the user's wildcard scopes (extending `direct` with each export's
    // target), keeping the full `designators` set for prefix matching. Everything else the
    // resolution found is kept as it is — above all its `aliases`, the infix type aliases those
    // scopes bring in, without which `Xml of "foo"` is written out as the refinement it expands
    // to. No wildcard imports, no reifier at all.
    if exportable.isEmpty then Syntax.Imports(designators, direct)
    else
      val statements: List[Text] = prelude.imports.map(_.tt) + imports

      val resolved: Syntax.Imports =
        exportsCache.let { (key, cached) => if key == statements then cached else Unset }.or:
          val fresh: Syntax.Imports = semanticReifier.imports(exportable, direct)
          exportsCache = (statements, fresh)
          fresh

      resolved.copy(designators = designators)

  // Renders a resolved type for DISPLAY (a result line's `: type`, a `def`'s return type),
  // abbreviated against the session's imports so it reads as the user wrote it — the same
  // abbreviation the diagnostics use, rather than the fully-qualified `Syntax.qualified`.
  private def renderType(syntax: Syntax)(using System): Text = syntax.text(using semanticImports)

  // A probed result type, rendered for display. A SINGLETON type carries the type it widens to as
  // well: the two differ exactly when the precise type is narrower than its base — `42` against
  // `Int` — which is the case worth annotating, and equality of the two `Syntax` trees is what says
  // so. Everything else (`List[Int]`, a refined `String { … }`) widens to itself and is shown
  // alone.
  private def typeText(result: Repl.ResultType)(using System): Repl.TypeText =
    Repl.NamedTypeText
      ( renderType(result.precise),
        if result.widened == result.precise then Unset else renderType(result.widened),
        Repl.typeNames(List(result.precise, result.widened)) )

  // Renders `notices` to the reply's diagnostics string, re-rendering the types embedded in error
  // messages through stenography when the compiler supplied semantic markup
  // (`-Zsemantic-diagnostics`); otherwise the plain messages. Types are abbreviated against the
  // session's imports (`semanticImports`) so they read as the user wrote them. The output targets
  // THIS session's front-end (`render`): coloured ANSI for `Inspect`. The (expensive) reifier is
  // built only when some notice actually carries markup — and when it is, the imports are resolved
  // through it (`Reifier#imports`, Soundness #1959), which extends the direct imports with the
  // targets of the `export` aliases in every wildcard-imported scope, so a type reached through a
  // prelude's export (`jacinta.Json` under `import soundness.*`) renders by its leaf name, as the
  // user would write it.
  private def renderDiagnostics(notices: List[Notice])(using System): Text = reifierLock:
    if notices.nil then t"" else
      val reifier: Optional[delicious.Reifier] =
        if notices.exists { (notice: Notice) => notice.markup.present } then semanticReifier
        else Unset

      // `semanticImports` has already resolved the wildcard scopes' exports (it used to be resolved
      // AGAIN here, for every designator, on every diagnostic).
      given Syntax.Imports = semanticImports

      SemanticRender.render(notices, reifier)

  // The compiler to use for the next line: the session's `Scalac` plus the flag of every setting
  // the user has switched on (`/set <name>`). `Scalac.Option` is contravariant in its version, so
  // an option built for this `version` is a valid extra flag for it.
  private def effectiveScalac: Scalac[version, Toolchain.Universe.Classfile] =
    val experimentalOn: Boolean = enabledSettings.has(t"experimental")

    // An enabled experimental language feature is only APPLIED while `experimental` is on — so
    // turning `experimental` off (without un-picking the features) can't leave a
    // `-language:experimental.X` flag stranded, which would make the compiler reject every line.
    val extra: List[Scalac.Option[version]] =
      Repl.settings
        .filter: setting => enabledSettings.has(setting.name)
        .filter: setting => !setting.experimental || experimentalOn
        .map: setting => Scalac.Option[version](setting.flag)

    // The wrapper objects are deliberately named `rs$line$N` (see `Layout.Standard.objectName`);
    // the `$` is intentional (and `StackTraceRender` keys frame-trimming off it), so silence the
    // compiler's "identifier should not contain `$`, which is reserved for internal compiler use"
    // warning rather than let it surface in every submission's diagnostics.
    val quiet: Scalac.Option[version] =
      Scalac.Option[version](t"-Wconf:msg=reserved for internal compiler use:s")

    // Emit SEMANTIC diagnostics: the compiler wraps each type it interpolates into an error message
    // with in-band markers carrying pickled TASTy, which `delicious` re-renders through stenography
    // (see `SemanticRender`). Harmless when unused — a plain consumer reads the marker-stripped
    // message.
    val semantic: Scalac.Option[version] = Scalac.Option[version](Repl.semanticDiagnostics)

    // The fork's opt-in behaviours that Soundness is compiled with (see the Soundness build's
    // `settings.scalaOptions`), enabled for every line: user code is compiled against Soundness
    // TASTy that assumes them — spreadable varargs, sealed given prefixes, capture-checking
    // repairs — and `-Zdiagnostic-givens` is what surfaces Soundness's missing-given advice
    // (frontier's `@internal.diagnostic` catch-all, `soundness.explainMissingContext`) as the
    // message of a failed implicit search, in place of the compiler's own.
    val fork: List[Scalac.Option[version]] =
      List
        ( t"-Zalias-captures", t"-Zdiagnostic-givens", t"-Zgiven-prefixes", t"-Zopaque-mutability",
          t"-Zpure-iarrays", t"-Zretains-bounds", t"-Zretains-skolems", t"-Zspreadable-varargs",
          t"-Zunboxed-pure-types", t"-Zunion-captures" )

      . map(Scalac.Option[version](_))

    // A SEEDED session (one built from a `Repl[version] { ... }` block) compiles in experimental
    // mode throughout. Its seed object is a recompile of trees typed in the host's compilation,
    // whose language features (`genericNumberLiterals` among them) mark what they touch as
    // experimental — so the seed compiler needs `-experimental` (see `ReplModuleCompiler`), which
    // in turn marks the seed object itself, and a line that imports it needs the flag too. An
    // unseeded session is untouched, so `/set experimental` still gates experimental mode there.
    val seeded: List[Scalac.Option[version]] =
      if prelude.seedTasty.nil || experimentalOn then Nil
      else List(Scalac.Option[version](t"-experimental"))

    val extras: List[Scalac.Option[version]] = List(quiet, semantic) + fork + seeded + extra
    Scalac(scalac.options + extras)

  // A line that has been COMPILED but not necessarily run. `compile` returns this so `react` can
  // ── The warm compiler session ────────────────────────────────────────────────────────────────
  // anthology's `Scalac.Session` (Soundness #1697) keeps ONE base context and ONE `Compiler` alive
  // across compiles, so a line pays to type its own source instead of re-loading the whole
  // classpath's symbol table every time — which is where the REPL's per-operation floor went. Two
  // properties of that API shape what follows:
  //
  //   * `session` is a scoped LOAN: the handle is a fresh capability that cannot escape its block,
  //     so the block has to stay open for as long as the session lives, rather than be re-entered
  //     per line;
  //   * dotc pins a context base to the thread of its first run, so every compile of one session
  //     must happen on the SAME thread.
  //
  // So the block runs on a dedicated daemon thread which services a request queue: a caller hands
  // over its sources and blocks until the reply arrives. Session output is a virtual directory,
  // `save`d to `out` — which is on the run classpath — so class loading, macro visibility and
  // `/bytecode`'s class-bytes read see exactly what they saw when each line was a separate,
  // `-d`-directed cold compile.
  //
  // A session fixes its compiler arguments when the block is entered, so anything that changes them
  // (`/set`, `/language`) or the classpath (`/classload`) RETIRES the session; the next compile
  // starts a fresh one. That costs one cold compile and loses nothing: every prior line is a
  // classfile on the classpath, not a retained symbol.
  // An escape hatch for A/B-ing the warm session against the old cold compiles: a developer
  // switch (`Repl.Switches`), which the invocation that started this session's server gave.
  private def coldCompiles: Boolean = switches.cold

  // An import as this session compiles it (`Repl.unadvised`), under its own switches.
  private def unadvised(statement: Text): Text = Repl.unadvised(statement, switches.eagerAdvice)

  private object Warm:
    // 64MB: dotc's typer/erasure recursion is deep, and the compile thread is a singleton, so the
    // reservation costs nothing per submission.
    val stackSize: Long = 64L*1024*1024

    // How often a caller waiting on the session thread re-checks that it is still alive.
    val pollInterval: Long = 100L

    // Stands in for a cause when the session thread is gone but left no trace of why.
    class DeadSession() extends Exception("the compiler session ended")

    // How many times `close` offers the session thread its `Retire`, each for `pollInterval`.
    val retireAttempts: Int = 100

    // A compile request and the single-use channel its result comes back on. `Retire` ends the
    // session block (and the thread with it). Each channel holds its one answer, so the session
    // thread hands it over without waiting: a caller that has gone (one that died waiting) must
    // not leave the session thread blocked on a rendezvous nobody will keep.
    enum Request:
      case Compile
        ( sources: Map[Text, Text], reply: juc.BlockingQueue[(Compiler.Result, List[Notice])] )
      // Something to run on the session thread with the session's front end (see `inspect`);
      // `done` is told when it has run, whether or not it threw.
      case Probe(run: Scalac.Session.Frontend -> Unit, done: juc.BlockingQueue[java.lang.Boolean])
      case Retire

  private class Warm(setup: Scalac.Setup[version, Toolchain.Universe.Classfile])(using System):
    private val requests: juc.SynchronousQueue[Warm.Request] = juc.SynchronousQueue()

    // The session handle is confined to `serve`, so the thread is started with a plain `Runnable`
    // (laundered pure: it captures only this `Warm`, whose state is the queue). The stack size is
    // given explicitly and generously: typing a line against the whole `soundness-all` classpath
    // recurses deeply enough to overflow a default thread stack (the main thread's is the process
    // stack — far larger — which is why the cold, caller-thread compiles never hit this).

    // The stack trace of whatever killed the session thread, if anything did — see `compile`.
    @volatile
    @scala.caps.unsafe.untrackedCaptures
    private var failure: Optional[StackTrace] = Unset

    // Compiles `sources` on the session thread and waits for the result. The `Process` never leaves
    // that thread — only the result and the notices, which are plain data.
    //
    // Hand-off and collection both poll rather than block outright: if the session thread has died
    // (its block threw where no compile could catch it), a plain `put`/`take` on the rendezvous
    // queue would wait for a partner that will never come, hanging the REPL. Instead each wait ends
    // as soon as the thread is gone, and the line reports the death as a compiler crash — which the
    // caller already knows how to render, and which retires the session so the next line opens a
    // fresh one.
    def compile(sources: Map[Text, Text]): (Compiler.Result, List[Notice]) =
      val reply: juc.BlockingQueue[(Compiler.Result, List[Notice])] = juc.ArrayBlockingQueue(1)
      val request = Warm.Request.Compile(sources, reply)

      def crashed: (Compiler.Result, List[Notice]) =
        (Compiler.Result.Crash(failure.or(StackTrace(Warm.DeadSession()))), Nil)

      var handed: Boolean = false

      while !handed && thread.isAlive do
        handed = requests.offer(request, Warm.pollInterval, juc.TimeUnit.MILLISECONDS)

      if !handed then crashed else
        var result: Optional[(Compiler.Result, List[Notice])] = Unset

        while result.absent && thread.isAlive do
          result = Optional(reply.poll(Warm.pollInterval, juc.TimeUnit.MILLISECONDS))

        // One last look: the thread may have replied and exited between the two checks.
        result.or(Optional(reply.poll(0, juc.TimeUnit.MILLISECONDS)).or(crashed))

    // Runs `probe` on the session thread with typechecked highlighting that types IN the
    // session (harlequin's `sessionScala`): against everything the session has compiled, and
    // without loading the classpath's symbol table again, as highlighting on its own does for
    // every snippet. `Unset` if the session thread is gone, or the probe threw. The result is
    // plain data; nothing of the session leaves its thread.
    def inspect[result](probe: Highlight ?=> result): Optional[result] =
      val found: Repl.Cell[Optional[result]] = Repl.Cell(Unset)
      val done: juc.BlockingQueue[java.lang.Boolean] = juc.ArrayBlockingQueue(1)

      val run: Scalac.Session.Frontend -> Unit = caps.unsafe.unsafeAssumePure: frontend =>
        given Scalac.Session.Frontend = frontend
        found.value = probe(using highlighting.sessionScala)

      val request = Warm.Request.Probe(run, done)
      var handed: Boolean = false

      while !handed && thread.isAlive do
        handed = requests.offer(request, Warm.pollInterval, juc.TimeUnit.MILLISECONDS)

      if handed then
        var finished: Boolean = false

        while !finished && thread.isAlive do
          finished = done.poll(Warm.pollInterval, juc.TimeUnit.MILLISECONDS) != null

      found.value

    // `true` when the session thread took the request within `pollInterval`.
    def retire(): Boolean =
      requests.offer(Warm.Request.Retire, Warm.pollInterval, juc.TimeUnit.MILLISECONDS)

    // Set once a compile has crashed, or a probe has died of an `Error`: the compiler's context
    // may be left half-updated by either, so the session answers that request and then ends, and
    // the next line opens a fresh one. Set before the answer is handed over, so whoever receives
    // it already sees the session as gone.
    @volatile
    @scala.caps.unsafe.untrackedCaptures
    private var spent: Boolean = false

    def alive: Boolean = thread.isAlive && !spent

    private val thread: Thread =
      val runnable: Runnable = caps.unsafe.unsafeAssumePure: () => serve()
      val created = Thread(null, runnable, "flame-compiler", Warm.stackSize)
      created.setDaemon(true)
      created.start()
      created

    private def serve(): Unit =
      try session()
      catch case error: Throwable => failure = StackTrace(error)

    private def session(): Unit = mute[Compiler.Event]:
      import strategies.throwUnsafely

      // The session thread is nobody's child: it is a daemon of this `Repl`, outliving any one
      // submission's supervisor, so its (synchronous) compiles run under an orphan monitor rather
      // than the caller's — which would tie the warm session's lifetime to one request. The monitor
      // is laundered pure at this boundary: as a capability it would otherwise be tracked into the
      // capture set of every method that reaches the session (the same seal `Sessions.vouchPure`
      // applies for the socket server).
      given monitor: Monitor = caps.unsafe.unsafeAssumePure(parasite.unsupervised.orphanMonitor)

      setup.session:
        var running: Boolean = true

        while running do requests.take().nn match
          case Warm.Request.Retire => running = false

          case Warm.Request.Probe(run, done) =>
            try run(compilation.frontend) catch
              case _: Exception => ()

              case _: Throwable =>
                spent = true
                running = false

            done.offer(java.lang.Boolean.TRUE)

          case Warm.Request.Compile(sources, reply) =>
            val result: (Compiler.Result, List[Notice]) =
              try
                val process = compilation.compile(sources)
                val outcome = process.complete()
                // Only a successful compile has classfiles worth materializing; a failed one leaves
                // the output directory untouched, exactly as the cold compile did.
                if outcome == Compiler.Result.Success then process.save(out)
                (outcome, process.notices)
              catch case error: Throwable => (Compiler.Result.Crash(error.stackTrace), Nil)

            result(0) match
              case Compiler.Result.Crash(_) =>
                spent = true
                running = false

              case _ =>
                ()

            reply.offer(result)

  // The scope inspector (see `ScopeInspector`) and the key — line index, compiler arguments and
  // classpath — it was opened with; as with the warm session, a change to any retires it.
  // `scopeCache` is the last answer and the line it was for: front-ends tokenize on every
  // keystroke, and a redraw with unchanged text must not typecheck again.
  @scala.caps.unsafe.untrackedCaptures
  private var inspector: Optional[ScopeInspector] = Unset

  @scala.caps.unsafe.untrackedCaptures
  private var inspectorKey: Optional[Text] = Unset

  @volatile
  @scala.caps.unsafe.untrackedCaptures
  private var scopeCache: Optional[(Text, List[Repl.ScopeBinding])] = Unset

  private val scopeLock: Mutex = Mutex()

  // The bindings the unfinished line `code` has introduced into scope so far — what its next
  // statement would see beyond the session's own definitions and imports (see `ScopeInspector`).
  // Only a line that spans several lines, or that the parser wants more of, can have opened a
  // scope; anything else answers `Nil` without a compile. The probe is wrapped exactly as a
  // submission would be (`layout.wrap`, with the history and session imports), as a statement
  // where the line can only be one and as the wrapper's result binding otherwise, so the marker
  // is typed in the same scope the real line would be.
  def scopeAt(code: Text)(using System): List[Repl.ScopeBinding] =
    if !(code.contains(t"\n") || Repl.incomplete(code)) then Nil
    else scopeCache.let { (forCode, found) => if forCode == code then found else Unset }.or:
      val found: List[Repl.ScopeBinding] = Repl.scopeProbe(code).lay(Nil): body =>
        val content: Text =
          if Repl.neverExpression(code) then body else t"final val __scope = $body"

        val source: Text = layout.wrap(index, historyImports(), contextImports(code), content)
        val offset: Int = source.offsetOf(ScopeInspector.marker, Rtl).let(_.n0).or(-1)
        val scalac: Scalac[version, Toolchain.Universe.Classfile] = effectiveScalac
        val path: Text = classpath()
        // The line index is part of the key: a fresh inspector per submitted line, since one that
        // is already open cannot see the wrapper classfile the latest submission added (see
        // `ScopeInspector`), and the probe's history imports name it.
        val key: Text = t"$index ${scalac.commandLineArguments.join(t" ")} $path"

        def open(): ScopeInspector =
          val fresh = ScopeInspector(List(t"-classpath", path) + scalac.commandLineArguments)
          inspector = fresh
          inspectorKey = key
          fresh

        val active: ScopeInspector = scopeLock:
          inspector.lay(open()): existing =>
            if inspectorKey.lay(true)(_ != key) then
              existing.retire()
              open()
            else
              existing

        if offset < 0 then Nil else active.inspect(source, offset, semanticImports)

      scopeCache = (code, found)
      found

  // The live warm session, and the compiler arguments and classpath it was opened with — a change
  // to either retires it (see `Warm`).
  @scala.caps.unsafe.untrackedCaptures
  private var warm: Optional[Warm] = Unset

  @scala.caps.unsafe.untrackedCaptures
  private var warmKey: Optional[Text] = Unset

  // The warm session for the effective compiler arguments and classpath, opened (or re-opened)
  // if either has changed since it was; `Unset` under `FLAME_COLD`. Called under `mutex`.
  private def warmSession()(using System): Optional[Warm] =
    if coldCompiles then Unset else
      val scalac: Scalac[version, Toolchain.Universe.Classfile] = effectiveScalac
      val path: LocalClasspath = classpath
      val key: Text = t"${scalac.commandLineArguments.join(t" ")} ${path()}"

      def open(): Warm =
        val fresh = Warm(scalac.on(path))
        warm = fresh
        warmKey = key
        fresh

      // Reuse the open session only when its key still matches; otherwise retire it and open a
      // fresh one. Phrased over the `Optional` rather than around it, so the session is a value we
      // hold rather than one we have to prove is there.
      warm.lay(open()): existing =>
        if !existing.alive then open()
        else if warmKey.lay(true)(_ != key) then
          existing.retire()
          open()
        else
          existing

  // For the tests: ends the warm session as an `Error` thrown in the midst of a probe does, and
  // answers whether it took the session with it.
  private[flame] def sabotage()(using System): Boolean = mutex:
    warmSession().lay(false): session =>
      session.inspect[Unit](throw jl.Error("sabotage"))
      !session.alive

  // Runs `probe` — a result-type, signature or completion probe — with typechecked highlighting:
  // in the warm session (see `Warm#inspect`), or, when there is none or it failed there, with a
  // compiler of the probe's own, as every probe once had. Called under `mutex`.
  private def typed[result](probe: Highlight ?=> result)(using System): result =
    def cold: result = probe(using highlighting.typecheckedScala(using scalac, classpath))

    if switches.coldProbes then cold
    else warmSession().lay(cold): session => session.inspect(probe).or(cold)

  // Compiles `sources` through the warm session, opening (or re-opening) it if the effective
  // compiler arguments or classpath have changed since it was opened. Called under `mutex`, which
  // is what keeps one submission's request/reply pair from interleaving with another's.
  private def warmCompile(sources: Map[Text, Text])(using System, Monitor, Probate)
  :   (Compiler.Result, List[Notice]) =

    val opened: Optional[Warm] = warmSession()

    def cold: (Compiler.Result, List[Notice]) =
      import strategies.throwUnsafely
      val process = effectiveScalac(classpath)(sources, out)
      (process.complete(), process.notices)

    opened.lay(cold): session =>
      val result = session.compile(sources)

      // A session that died takes its key with it, so the next line opens a fresh one rather than
      // handing every subsequent compile to a corpse.
      if !session.alive then
        warm = Unset
        warmKey = Unset

      result

  // Releases everything this `Repl` holds beyond its own fields: the warm session's thread and the
  // scope inspector's, each of which keeps a whole compiler reachable for as long as it runs (so a
  // `Repl` that is merely dropped is never collected), and the values its lines filed in
  // `ReplBridge` and `ReplContext`. Taken under `mutex`, so no compile is in flight on the session
  // thread, which is therefore waiting for its next request and takes the `Retire` promptly. The
  // `Repl` stays usable: a later line opens a fresh session, as after a `/set`. A session thread
  // that has not taken the `Retire` within `Warm.retireAttempts` offers is stuck in work of its
  // own, and is abandoned — it is a daemon — rather than waited on forever.
  def close(): Unit =
    interrupt()

    mutex:
      warm.let: session =>
        def retire(attempts: Int): Unit =
          if attempts > 0 && session.alive && !session.retire() then retire(attempts - 1)

        retire(Warm.retireAttempts)

      warm = Unset
      warmKey = Unset

    scopeLock:
      inspector.let(_.retire())
      inspector = Unset
      inspectorKey = Unset

    primeEpoch.incrementAndGet()
    primeable = false
    scopeCache = Unset
    reifierCache = Unset
    importsCache = Unset
    exportsCache = Unset
    ReplContext.clear(session)
    ReplBridge.clear(session)

  // Closes this `Repl` for good: `close`, and then the directory its lines were compiled into is
  // deleted, after which no further line can be compiled. For a `Repl` that is being let go —
  // a session whose last connection has gone, or a scratch one — which would otherwise leave
  // every class it made in the temporary directory for as long as the machine is up.
  def dispose(): Unit =
    close()
    Repl.discard(out.encode)

  // ── Priming ──────────────────────────────────────────────────────────────────────────────────
  // A session's first line is far slower than its later ones: nothing of the compiler is loaded
  // until it is submitted, and then the JVM loads and warms dotc and the rendering code, and the
  // session opens its warm compiler and builds its reifier, all while the user waits. But a session
  // is opened some seconds before its first line is finished being typed, so `prime` does that
  // work in the background in the meantime, on a thread of its own:
  //
  //   * once per JVM, it runs `Repl.primingLines` in a SCRATCH session, which is then closed — real
  //     lines, taking exactly the paths a user's will, without touching this session's state;
  //   * for this session, it opens the warm compiler with a source nothing refers to, and builds
  //     the semantic imports (`primeSession`). That part is repeated when a `/set`, `/language` or
  //     `/classload` retires them.
  //
  // It never holds a real line up for work the line would not have done itself: the scratch
  // session has its own compiler and mutex, and the session's part stands aside while a
  // submission is pending. A failure is no more than a first line that is as slow as it was.
  //
  // `onProgress` is told `(done, total)` as the work proceeds, and `done == total` when it is over
  // — which, once the JVM is warm, is a moment after it began.
  private val primeLock: Mutex = Mutex()
  private val primeEpoch: juc.atomic.AtomicInteger = juc.atomic.AtomicInteger(0)

  @scala.caps.unsafe.untrackedCaptures
  private var primer: Optional[Thread] = Unset

  @scala.caps.unsafe.untrackedCaptures
  private var primeAgain: Boolean = false

  @scala.caps.unsafe.untrackedCaptures
  private var primeListeners: List[(Int, Int) -> Unit] = Nil

  @scala.caps.unsafe.untrackedCaptures
  private var primeDone: Int = 0

  // Set by `prime` and unset by `close`: only a session somebody asked to have primed is primed
  // again after a change of settings, and a closed one never is.
  @volatile
  @scala.caps.unsafe.untrackedCaptures
  private var primeable: Boolean = false

  // Whether a primer is at work, for a caller that wants to wait it out.
  def priming: Boolean = primeLock(primer.present)

  def prime(onProgress: (Int, Int) => Unit = (_, _) => ())(using System, Probate): Unit =
    if !switches.unprimed then primeLock:
      primeable = true

      if primer.present then
        // Somebody else's primer: a listener joins it if it is still reporting.
        if !primeListeners.nil then
          val listener: (Int, Int) -> Unit = caps.unsafe.unsafeAssumePure(onProgress)
          primeListeners = listener :: primeListeners
          safely(listener(primeDone, Repl.primingTotal))
      else
        primeDone = 0
        primeListeners = List(caps.unsafe.unsafeAssumePure(onProgress))
        safely(onProgress(0, Repl.primingTotal))
        launchPrimer(Repl.jvmPrimed.compareAndSet(false, true))

  // Primes the session's own part again, after a change that retired its compiler. Silent: no
  // listener outlives the priming it asked for.
  private def reprime()(using System, Probate): Unit =
    if primeable && !switches.unprimed then primeLock:
      if primer.present then primeAgain = true else launchPrimer(false)

  // Called under `primeLock`. The thread has the compile thread's stack, since the scratch
  // session types its lines on it.
  private def launchPrimer(cold: Boolean)(using System, Probate): Unit =
    val runnable: Runnable = caps.unsafe.unsafeAssumePure: () => runPrimer(cold)
    val created = Thread(null, runnable, "flame-primer", Warm.stackSize)
    created.setDaemon(true)
    created.setPriority(Thread.MIN_PRIORITY)
    primer = created
    created.start()

  private def progress(done: Int): Unit = primeLock:
    primeDone = done
    primeListeners.each: listener => safely(listener(done, Repl.primingTotal))
    if done >= Repl.primingTotal then primeListeners = Nil

  private def runPrimer(cold: Boolean)(using System, Probate): Unit = mute[Compiler.Event]:
    // An orphan monitor, for the reason the warm session has one (see `Warm#session`).
    given monitor: Monitor = caps.unsafe.unsafeAssumePure(parasite.unsupervised.orphanMonitor)

    try
      // The session's own part comes first: it is what the user's first line needs most, and on
      // a JVM that has compiled nothing it is the first compile, so most of the loading too.
      safely(primeSession())

      if cold then
        val scratch: Repl[version] = Repl.make[version](Repl.Prelude.empty, render, switches)
        var done: Int = Repl.primingSession
        progress(done)

        try
          Repl.primingLines.each: (line, share) =>
            // A line of the user's own goes first: the two would only compete for the machine.
            while pendingSubmissions.get > 0 do jl.Thread.sleep(10)
            safely(scratch.react(0, line))
            done += share
            progress(done)
        finally scratch.dispose()

      var more: Boolean = true

      while more do
        progress(Repl.primingTotal)

        more = primeLock:
          val again: Boolean = primeAgain
          primeAgain = false
          if !again then primer = Unset
          again

        if more then safely(primeSession())

    catch case _: Throwable => ()
    finally
      progress(Repl.primingTotal)
      primeLock { primer = Unset }

  // The session's own part: its warm compiler, opened by a source no line will ever name, and its
  // semantic imports. Neither is begun once a line is pending (which will do the same itself) or
  // the session has been closed.
  private def primeSession()(using Monitor, System, Probate): Unit logs Compiler.Event =
    val epoch: Int = primeEpoch.get
    def wanted: Boolean = primeEpoch.get == epoch && pendingSubmissions.get == 0

    // The `/set` that asked for this is itself a submission, pending for a moment yet.
    var patience: Int = 40

    while pendingSubmissions.get > 0 && patience > 0 do
      jl.Thread.sleep(5)
      patience -= 1

    // What an expression line compiles to (see `expressionCode`), so that the session's compiler
    // has typed the rendering of a result before it is asked for one — but under a name of its
    // own, never run, and not in `history`.
    val body: List[Text] =
      expressionCode(t"primed", t"prime", t"1").lines.map: (line: Text) => t"  $line"

    val source: Text = (contextImports(t"1") + (t"object flamePrimer:" :: body)).join(t"\n")

    mutex:
      if wanted then warmCompile(Map(t"flamePrimer.scala" -> source))

    if wanted then semanticImports

  // commit the (mutable, mutex-guarded) session state during compilation and then run the object
  // load OUTSIDE the mutex: `Complete` is a line that produced its final `Outcome` already (a
  // compile failure, or a `/`-command that runs nothing), while `Deferred` carries the object load
  // as a thunk that `react` executes off the mutex — so an independent later line can compile and
  // run while this one is still executing. A later line that DEPENDS on this one blocks naturally
  // on the JVM's per-class initialization lock the first time it touches this line's wrapper
  // object.
  private enum Built:
    case Complete(outcome: Outcome)
    case Deferred(run: () => Outcome)

  // ── Interruption ─────────────────────────────────────────────────────────────────────────────
  // A line submitted through `react` runs on a thread of its own, which `/interrupt` (or the
  // session's closing) interrupts. That stops a line which is sleeping, waiting, or blocked on
  // interruptible I/O, and one that checks for it; the JVM offers no way to stop a thread that
  // does none of these (`Thread.stop` is gone), so a line that has not ended `Repl.grace` after it
  // was asked to is left behind: its submission is answered as interrupted, and its thread, a
  // daemon at the lowest priority, runs on until it ends of its own accord or the process does.
  private final class Interruption:
    @volatile private var asked: Long = 0L
    @volatile private var thread: Optional[Thread] = Unset

    def requested: Boolean = asked != 0L
    def stray: Boolean = thread.lay(false)(_.isAlive)

    def interrupt(): Unit = synchronized:
      if asked == 0L then asked = jl.System.nanoTime.max(1L)
      thread.let(_.interrupt())

    // What `body` made, or `Unset` if it was interrupted before it began, or is running still
    // (`stray`) after it was.
    def run[result](body: () => result): Optional[result] =
      val found: Repl.Cell[Optional[result]] = Repl.Cell(Unset)
      val thrown: Repl.Cell[Optional[Throwable]] = Repl.Cell(Unset)

      val runnable: Runnable = caps.unsafe.unsafeAssumePure: () =>
        try found.value = body() catch case error: Throwable => thrown.value = error

      val created = Thread(null, runnable, "flame-line", Warm.stackSize)
      created.setDaemon(true)

      val started: Boolean = synchronized:
        if requested then false else
          thread = created
          created.start()
          true

      if !started then Unset else
        def expired: Boolean = asked != 0L && jl.System.nanoTime - asked > Repl.grace

        // Whoever is waiting may be interrupted in turn (its task cancelled): the line is then
        // asked to stop, and waited on as before.
        while created.isAlive && !expired do
          try created.join(Warm.pollInterval) catch case _: InterruptedException => interrupt()

        if created.isAlive then
          created.setPriority(Thread.MIN_PRIORITY)
          Unset
        else
          thrown.value.let(throw _)
          found.value

  // The lines now running, and those left behind (see `Interruption`). `interruptible` is set
  // while `react` builds a line, so that only its lines are run apart: `interpret` runs a line on
  // its caller's thread, as it always has.
  private val running: juc.ConcurrentHashMap[Interruption, java.lang.Boolean] =
    juc.ConcurrentHashMap()

  private val strays: juc.ConcurrentHashMap[Interruption, java.lang.Boolean] =
    juc.ConcurrentHashMap()

  @volatile
  @scala.caps.unsafe.untrackedCaptures
  private var interruptible: Boolean = false

  // Asks every line this session is running to stop, and those left behind once more; answers how
  // many of each there were.
  def interrupt(): (Int, Int) =
    var lines: Int = 0
    var left: Int = 0

    strays.keySet.nn.forEach: stray =>
      if stray.nn.stray then
        stray.nn.interrupt()
        left += 1
      else strays.remove(stray)

    running.keySet.nn.forEach: line =>
      line.nn.interrupt()
      lines += 1

    (lines, left)

  // An interrupted line is taken out of the history: its wrapper never finished initializing, so
  // a later line that touched it would fail, or, behind one still running, wait forever.
  private def forget(name: Text): Unit = mutex { history = history.filter(_ != name) }

  // Post-processes a built line's eventual `Outcome.Ran` (leaving failures untouched), preserving
  // the deferred-run structure so the transformation runs off the mutex with the load.
  private def mapRan(built: Built^)(map: Outcome.Ran -> Outcome): Built^{built} = built match
    case Built.Deferred(run) =>
      // The new deferred run closes over `run`, a field of `built`, and over `map`, which is
      // pure: it captures nothing `built` does not. The checker cannot see that a pattern-bound
      // field lies within the scrutinee's captures, so the result is vouched to.
      caps.unsafe.unsafeAssumePure:
        Built.Deferred: () =>
          run() match
            case ran: Outcome.Ran => map(ran)
            case other            => other

    case complete => complete

  // The notices of a compile of `file`, their spans rewritten into the user's coordinates (see
  // `compile`): `bodyLine` is the line of the wrapped source the user's first line sits on.
  private def positioned
    ( raw: List[Notice], file: Text, bodyLine: Int, code: Text, origin: Optional[Text] )
  :   List[Notice] =

    val typed: Text = origin.or(code)
    val userLines: Int = typed.lines.size
    val firstCode: Text = code.lines.head.or(t"")
    val firstUser: Text = typed.lines.head.or(t"")

    val prefix: Optional[Int] =
      if firstCode.ends(firstUser) then firstCode.length - firstUser.length else Unset

    val mapped: List[(Notice, Notice)] = raw.map: (notice: Notice) =>
      val span: Optional[Span] =
        if notice.file != file then Unset
        else prefix.let: (prefix: Int) =>
          notice.span.let: (span: Span) =>
            Repl.userSpan(span, bodyLine, layout.indent, prefix, userLines)

      (notice, notice.copy(span = span))

    // A line which fails to type leaves its binding without a type, and the generated line that
    // renders the binding (see `renderInto`) then fails too, in terms the user never wrote: an
    // ambiguity among `Presentable` instances, say. That error is a consequence and not a
    // finding, so an error on a generated line after the user's text is dropped when the text
    // itself has one. Alone it is kept, as the only account of the failure there is.
    def consequent(notice: Notice): Boolean =
      notice.importance == Compiler.Importance.Error && notice.file == file &&
        notice.span.lay(false)(_.startLine.lay(false)(_.n0 >= bodyLine + userLines))

    val located: Boolean = mapped.exists: (_, notice) =>
      notice.importance == Compiler.Importance.Error && notice.span.present

    mapped.filter { (notice, _) => !(located && consequent(notice)) }.map(_(1))

  // ── Missing-given advice ─────────────────────────────────────────────────────────────────────
  // Soundness explains a missing given — which givens would have done, and what each of those
  // lacks — but the explanation takes seconds to work out, and its catch-all implicit is tried
  // by every implicit search that fails, in lines that compile as in those that do not. So no
  // line is compiled with it (see `Repl.unadvised`), and a line that fails for want of a given
  // is compiled a SECOND time with it: by a compiler of its own, off the session's mutex, so the
  // session is free meanwhile. `compile` leaves here the search for that advice, for `react` to
  // pick up under the same hold of the mutex. Under `react` (`seekAdvice`) the search starts the
  // moment the first compile of the line shows the need, so it runs alongside whatever the line
  // compiles next (the statement fallback of a rejected expression) and the rendering of its
  // diagnostics; any other caller leaves it unstarted, so it costs nothing unless it is wanted.
  @scala.caps.unsafe.untrackedCaptures
  private var pendingAdvice: Optional[Seeking] = Unset

  @volatile
  @scala.caps.unsafe.untrackedCaptures
  private var seekAdvice: Boolean = false

  // A search for advice (see `seek`), started on demand — at most once — and then awaited, or
  // handed on to a sink, from any thread.
  private final class Seeking(advice: () -> List[Notice]):
    private val found: Repl.Cell[Optional[List[Notice]]] = Repl.Cell(Unset)

    @scala.caps.unsafe.untrackedCaptures
    private var thread: Optional[Thread] = Unset

    def start(): Thread = synchronized:
      thread.or:
        val started: Thread = seek(advice)(found.value = _)
        thread = started
        started

    // What the search found, once it has ended: the advised notices, or `Unset`.
    def await(): Optional[List[Notice]] =
      start().join()
      found.value

    // Hands what the search finds to `sink`, from a thread of its own, without waiting for it.
    def deliver(sink: Optional[List[Notice]] => Unit): Unit =
      val runnable: Runnable = caps.unsafe.unsafeAssumePure: () =>
        val result: Optional[List[Notice]] = try await() catch case _: Throwable => Unset
        safely(sink(result))

      val created = Thread(null, runnable, "flame-advised", Warm.stackSize)
      created.setDaemon(true)
      created.start()

  // The notices of `source` compiled with the advice, cold, into a directory nothing reads.
  private def advise
    ( scalac: Scalac[version, Toolchain.Universe.Classfile],
      path:   LocalClasspath,
      file:   Text,
      source: Text )
    ( using System, Probate )
  :   List[Notice] =

    mute[Compiler.Event]:
      import strategies.throwUnsafely
      given monitor: Monitor = caps.unsafe.unsafeAssumePure(parasite.unsupervised.orphanMonitor)
      val scratch: Path on Linux = temporaryDirectory/Uuid()(using capricious.Random.secure)

      try
        scratch.create[Directory]()
        val process = scalac(path)(Map(file -> source), scratch)
        process.complete()
        process.notices
      finally
        Repl.discard(scratch.encode)

  // Runs `advice` on a thread with the compile thread's stack, handing what it found to `sink`:
  // the advised notices if the compile reported an error, as it should, and `Unset` otherwise.
  private def seek(advice: () -> List[Notice])(sink: Optional[List[Notice]] => Unit): Thread =
    val runnable: Runnable = caps.unsafe.unsafeAssumePure: () =>
      val found: Optional[List[Notice]] =
        try
          val notices: List[Notice] = advice()
          if notices.exists(_.importance == Compiler.Importance.Error) then notices else Unset
        catch case _: Throwable => Unset

      safely(sink(found))

    val created = Thread(null, runnable, "flame-advice", Warm.stackSize)
    created.setDaemon(true)
    created.start()
    created

  // Compiles `code` as the next wrapper object and, on success, returns a `Deferred` whose thunk
  // loads it (running its body) — off the mutex. `rendered` is evaluated after a successful run to
  // supply the `Outcome.Ran` value — `Unset` for statements, or the inspected result for an
  // expression line. `onOutput` receives each chunk of the run's stdout as it appears (async mode).
  private def compile
    ( imports: List[Text], code: Text, onOutput: Text => Unit, origin: Optional[Text] = Unset )
    ( rendered: => Optional[Text] )
    ( using Monitor, System, Probate )
  :   (Built^{onOutput, rendered}) logs Compiler.Event raises Compiler.Error raises Async.Error =

    val name:    Text = layout.objectName(index)
    val imported: List[Text] = lineImports.or(historyImports())
    val source:  Text = layout.wrap(index, imported, imports, code)
    val (outcome, raw) = warmCompile(Map(t"$name.scala" -> source))

    // A line that failed for want of a given is worth compiling again WITH the advice (see
    // `Repl.unadvised`): under `react`, at once, while the line goes on to be compiled otherwise
    // and diagnosed; else when (and if) it is wanted. The first compile of the line to need it
    // starts the search, and a later one (the statement fallback of an expression) keeps it,
    // since its notices are positioned against the line as typed, either way.
    val wanting: Boolean = outcome == Compiler.Result.Failure && Repl.missingGiven(raw)

    if wanting && advisable && pendingAdvice.absent then
      val advisedImports: List[Text] = imports.map(Repl.advised)
      val advisedSource: Text = layout.wrap(index, imported, advisedImports, code)
      val scalac: Scalac[version, Toolchain.Universe.Classfile] = effectiveScalac
      val path: LocalClasspath = classpath
      val line: Int = layout.bodyLine(imported, advisedImports)

      val search: () -> List[Notice] = caps.unsafe.unsafeAssumePure: () =>
        val advised: List[Notice] = advise(scalac, path, t"$name.scala", advisedSource)
        positioned(advised, t"$name.scala", line, code, origin)

      val seeking: Seeking = Seeking(search)
      if seekAdvice then seeking.start()
      pendingAdvice = seeking

    // Every notice's span is rewritten into the USER's coordinates (`Repl.userSpan`), or dropped
    // when it lies outside the user's text, so the front-ends can underline it in the submitted
    // line. `origin` is the line as the user typed it; `code` embeds it — verbatim on every line
    // but the first, which a binding prefix (`final val x = `) may precede, measured here as
    // whatever the first line of `code` has in front of the first line of `origin`. A `code` that
    // does not embed `origin` that way (a probe) yields no positions.
    val notices: List[Notice] =
      positioned(raw, t"$name.scala", layout.bodyLine(imported, imports), code, origin)

    outcome match
      case Compiler.Result.Crash(trace) =>
        Built.Complete(Outcome.Crashed(notices, trace))

      case Compiler.Result.Failure =>
        Built.Complete(Outcome.Rejected(notices))

      case Compiler.Result.Success =>
        index += 1
        record(name, origin.or(code))

        // Registered here, under `mutex`, so that an `/interrupt` which arrives before the line
        // has begun to run still finds it.
        val interruption: Optional[Interruption] =
          if !interruptible then Unset else
            val fresh = Interruption()
            running.put(fresh, java.lang.Boolean.TRUE)
            fresh

        Built.Deferred: () =>
          // Capture whatever the user's code prints to stdout. Scala's `println` writes to
          // `scala.Console.out` (a thread-local, set by `withOut`), while Java code writes to the
          // process-global `System.out` (routed to this thread by `Diversions.threaded`). Both
          // land in `captured`, which also TEES to `onOutput`: on each flush (an auto-flushing
          // `PrintStream` flushes after every write/`println`) the newly-captured bytes are decoded
          // and handed to the sink, so async mode can stream stdout as it appears. The full text is
          // still returned in `output`.
          // stdout and stderr are captured into ONE ordered list of runs — a run per stretch of
          // consecutive writes to the same stream — so their interleaving is preserved; each is
          // rendered tagged (see `Repl.segments`). A sink's flush (an auto-flushing `PrintStream`
          // flushes after every write/`println`) decodes the bytes written since its last flush and
          // hands them, tagged, to `onOutput`, so async mode can stream either stream as it
          // appears. Most recent run first, so the run in hand is the head; reversed when it is
          // drained.
          var runs: List[(Text, ji.ByteArrayOutputStream)] = Nil
          val runsLock: Mutex = Mutex()

          // Captures `onOutput` (impure), so the sinks' types are left to infer rather than pinned
          // pure.
          def sink(stream: Text) = new ji.OutputStream:
            @scala.caps.unsafe.untrackedCaptures
            private var pending: ji.ByteArrayOutputStream = ji.ByteArrayOutputStream()

            private def current(): ji.ByteArrayOutputStream =
              runs.head.let { run => if run(0) == stream then run(1) else Unset }.or:
                val fresh = ji.ByteArrayOutputStream()
                runs = (stream, fresh) :: runs
                fresh

            def write(byte: Int): Unit = runsLock:
              current().write(byte)
              pending.write(byte)

            override def write(bytes: scala.Array[Byte] | Null, off: Int, len: Int): Unit =
              runsLock:
                current().write(bytes, off, len)
                pending.write(bytes, off, len)

            override def flush(): Unit =
              val chunk: Optional[Text] = runsLock:
                if pending.size == 0 then Unset else
                  val text: Text = pending.toString("UTF-8").nn.tt
                  pending.reset()
                  text

              chunk.let: (text: Text) => safely(onOutput(Repl.tagged(stream, text)))

          val out: ji.PrintStream = ji.PrintStream(sink(Repl.stdoutStream), true, "UTF-8")
          val err: ji.PrintStream = ji.PrintStream(sink(Repl.stderrStream), true, "UTF-8")

          def output: Text =
            out.flush()
            err.flush()

            runsLock:
              runs.reverse
              . map: (stream, bytes) => Repl.tagged(stream, bytes.toString("UTF-8").nn.tt)
              . join

          def perform(): Outcome =
            try
              // Seed accessors read their session from this thread-local.
              ReplBridge.setCurrentSession(session)

              // The ambient `Stdio`'s termcap for this run: ANSI in the terminal, plain on the
              // web.
              val termcap: Termcap = render match
                case Repl.Rendering.Exhibit(false) => termcapDefinitions.basicTermcap
                case _                             => termcapDefinitions.xterm256Termcap

              ReplStdio.withTermcap(termcap):
                Diversions.threaded(out, err):
                  scala.Console.withOut(out)(scala.Console.withErr(err)(loader.on(t"$name$$")))

              Outcome.Ran(notices, rendered, output)
            catch
              case error: ExceptionInInitializerError =>
                Outcome.Threw(notices, Optional(error.getCause).or(error), output)

              // Running arbitrary user code can throw anything, including `Error`s
              // (`LinkageError`, `StackOverflowError`, …), which must not escape and
              // kill the session.
              case error: Throwable =>
                Outcome.Threw(notices, error, output)

          interruption.lay(perform()): interruption =>
            def interrupted: Outcome =
              forget(name)
              Outcome.Threw(notices, Repl.Interrupted(interruption.stray), output)

            try
              interruption.run(() => perform()) match
                case _: Outcome.Threw if interruption.requested => interrupted
                case outcome: Outcome                           => outcome

                case _ =>
                  if interruption.stray then strays.put(interruption, java.lang.Boolean.TRUE)
                  interrupted

            finally running.remove(interruption)

  // The import statements a submitted line introduces — each `;`-or-newline segment that
  // begins with `import`, so any definition or expression sharing the line is left out
  // (those persist as history members, or not at all). A single `import a.*, b.C` statement
  // is a SEQUENCE of imports: its comma-separated clauses are split into one `import` each, so
  // the session tracks (and confirms, lists, and un-imports) them individually.
  private def importsIn(line: Text): List[Text] =
    line.lines.flatMap(_.cut(t";")).map(_.trim).filter(_.starts(t"import ")).flatMap: statement =>
      importClauses(statement.chomp(t"import ")).map: clause => t"import $clause"

  // Splits an import clause-list on its top-level commas — those outside any `{…}` selector group
  // (or `[…]`/`(…)`), which are separators between clauses, not within one — trimming each clause
  // and dropping empties. E.g. `a.*, b.{c, d}, e.given` → `a.*`, `b.{c, d}`, `e.given`.
  private def importClauses(clauses: Text): List[Text] =
    val (parts, last, _) = clauses.fuse((Nil: List[Text], t"", 0)):
      val (parts, current, depth) = state

      next match
        case char @ ('{' | '[' | '(') => (parts, t"$current$char", depth + 1)
        case char @ ('}' | ']' | ')') => (parts, t"$current$char", depth - 1)
        case ',' if depth == 0        => (List(current.trim) + parts, t"", 0)
        case char                     => (parts, t"$current$char", depth)

    val collected: List[Text] = List(last.trim) + parts
    collected.reverse.filter: (part: Text) => part != t""

  // A persistent import whose ROOT names a session definition — `import Foo.Bar`, where `Foo` was
  // defined on an earlier line — cannot be re-injected verbatim: the persistent imports are emitted
  // at FILE scope, outside the wrapper object, whereas `Foo` is a member of an earlier wrapper and
  // is only in scope INSIDE the wrapper, through the history imports. (On the line that introduces
  // it the import sits in the wrapper body, so it compiles; every later line would then fail with
  // `Not found: Foo`.) Such a root is therefore requalified against the wrapper object that defines
  // it — `import rs$line$3.Foo.Bar` — which resolves from anywhere. The LAST wrapper binding the
  // name wins, matching the shadowing that the history imports' exclusions arrange between
  // wrappers, and matching a REPL's late binding: redefining `Foo` repoints an earlier `import
  // Foo.Bar`. The user-written form is what `imports` stores, so `/context` and `/unimport` still
  // show and match the import as it was typed.
  private def qualifyImport(statement: Text): Text =
    val body: Text = importClause(statement)
    val root: Text = body.cut(t".").head.trim

    val owner: Optional[Text] =
      history.reverse.seek: wrapper => historyMembers(_.lookup(wrapper, Set())).has(root)

    owner match
      case wrapper: Text => t"import $wrapper.$body"
      case _             => statement

  // The user's persistent imports, in the form they must take outside the wrapper object.
  private def sessionImports: List[Text] = imports.map(qualifyImport)

  // The imports to prepend to a line's wrapper: the prelude's plus the user's accumulated
  // imports, minus any the line itself repeats (so re-importing the same path never makes
  // a duplicate import within one wrapper's scope).
  private def contextImports(line: Text): List[Text] =
    val repeated = importsIn(line)
    def keep(statement: Text): Boolean = !repeated.has(statement)

    val kept: List[Text] =
      prelude.imports.map(_.tt).filter(keep) + imports.filter(keep).map(qualifyImport)

    ambientImports + kept.map(unadvised)

  // The imports every line gets WITHOUT asking, and that `/context` does not list and `/unimport`
  // cannot remove — the REPL's equivalent of the console `println` writes to. Just the ambient
  // `Stdio` provider (see `ReplStdio`), so `Out.println` prints as `println` does. Only in an
  // EXPERIMENTAL compile: flame (like every Soundness library) is built with experimental language
  // features, which mark its definitions `@experimental`, so a line compiled without the flag may
  // not so much as import the provider — and could not name `Stdio` or `Out` either (the trait
  // `Stdio` itself is marked), so it loses nothing by going without.
  private def ambientImports: List[Text] =
    if experimentalCompile then
      List
        ( t"import flame.ReplStdio.provider",
          t"import flame.ReplContext.{ambient, workingDirectory, environment, system}" )
    else
      Nil

  // Whether lines compile with `-experimental`: switched on with `/set experimental`, or always, in
  // a seeded session (see `effectiveScalac`).
  private def experimentalCompile: Boolean =
    enabledSettings.has(t"experimental") || !prelude.seedTasty.nil

  // The two lines that render the value bound to `ref` and stash the rendering under `key` for
  // the outcome: an `@experimental` initializer (experimental mode is enabled just here, since
  // spectacular `inspect` is `@experimental`, so the line compiles even when the session is not
  // in experimental mode) whose body renders per the session's `render` mode: `Inspect` uses
  // `.inspect` (teletype text), `Exhibit` uses `flame.ExhibitRender.render` (the `Presentable`
  // cascade, to the model's blocks). The rendering runs INSIDE the wrapper, where `ref`'s static
  // type is known.
  //
  // The exhibit's media instances (`pyrocosm-media`: a raster as an image, an SVG as a drawing)
  // are named givens, so they are imported here, INSIDE the initializer: `render` is inline and
  // its `summonFrom` resolves where it is expanded, so an import within `ExhibitRender` would
  // not be seen, and an import at file scope would name `@experimental` definitions in a line
  // compiled without the flag. In lexical scope they outrank `Presentable`'s own fallback.
  private def renderInto(ref: Text, key: Text): List[Text] =
    val put: Text = render match
      case Repl.Rendering.Inspect =>
        t"flame.ReplBridge.put(${session.toString.tt}L, \"$key\", flame.InspectRender.render($ref))"

      case Repl.Rendering.Exhibit(_) =>
        val media: Text = t"import pyrocosm.{daubPresentable, rasterPresentable, svgPresentable}; "
        val id: Text = session.toString.tt
        t"${media}flame.ReplBridge.put(${id}L, \"$key\", flame.ExhibitRender.render($ref))"

    List
      ( t"@scala.annotation.experimental private val ${ref}_shown: scala.Unit =",
        t"  { $put }" )

  // `final val`, matching the probe in `Repl.resultType`: it is what gives a constant expression
  // its singleton type, so the binding really has the precise type the result line reports — `42`
  // is a `42`, not an `Int` that was described as one.
  private def expressionCode(name: Text, key: Text, line: Text): Text =
    val lines: List[Text] = t"final val $name = $line" :: renderInto(name, key)
    lines.join(t"\n")

  // Like `expressionCode`, but for a line that is just an existing identifier: the value is bound
  // to a PRIVATE, differently-named val (`${name}_echo`, not `val $name = $name`, which would be a
  // self-reference) — so nothing new is imported by later lines and no fresh numbered name is
  // minted; the result is shown under the name the user already has. The bound `val` is NOT
  // `@experimental`, so an experimental identifier is still rejected outside experimental mode
  // (only the `inspect` renderer, which is itself `@experimental`, sits in that scope).
  private def echoCode(name: Text, key: Text, line: Text): Text =
    val bound: Text = t"${name}_echo"
    val lines: List[Text] = t"private final val $bound = $line" :: renderInto(bound, key)
    lines.join(t"\n")

  // The probe object body for `/tasty <expr>`: it reflects `<expr>`'s typed AST with hyperbole's
  // `syntax` macro (which runs at compile time and reifies the tree WITHOUT evaluating `<expr>`)
  // and renders it via `flame.TastyRender` — under `Exhibit` as a tree block, stashed under `key`
  // through `ReplBridge` as a result's exhibit is (see `renderInto`), so the outcome carries it as
  // its value; under `Inspect` as a coloured ANSI table, printed, so the render is captured as the
  // line's `output`. Wrapped by `layout.wrap`, it sits inside the numbered object with the
  // history imports, so `<expr>` sees the session's prior imports and definitions.
  // The `val` is `@experimental` because hyperbole (`Introspect`/`internal`) is itself experimental
  // (built with `genericNumberLiterals`); the annotation enables experimental mode for its
  // initializer, so no session-wide `/set experimental` is needed — exactly as `expressionCode`
  // does for the `@experimental` `inspect` renderer.
  private def tastyProbe(expr: Text, key: Text): Text =
    val tree: Text = t"hyperbole.Introspect.syntax(false)($expr)"

    val body: Text = render match
      case Repl.Rendering.Inspect =>
        t"scala.Predef.print(flame.TastyRender.render($tree))"

      case Repl.Rendering.Exhibit(_) =>
        val id: Text = session.toString.tt
        t"flame.ReplBridge.put(${id}L, \"$key\", flame.TastyRender.blocks($tree))"

    List
      ( t"@scala.annotation.experimental private val tastyRendered: scala.Unit =",
        t"  $body" )

    . join(t"\n")

  // `/tasty <expr>` shows the rendered TASTy (typed AST) of an expression — e.g. `/tasty (x: Int)
  // => x + 1` or `/tasty List(1, 2, 3).map(_ + 1)`. It compiles the probe above in the session
  // scope; the expression is only type-checked and reflected, never run. A blank argument prints
  // usage.
  private def tasty(line: Text, onOutput: Text => Unit)(using Monitor, System, Probate)
  :   (Built^{onOutput}) logs Compiler.Event raises Compiler.Error raises Async.Error =

    val expr: Text = line.skip(t"/tasty".length).trim

    if expr == t"" then Built.Complete(Outcome.Ran(Nil, Unset, t"Usage: /tasty <expression>\n"))
    else
      val key: Text = t"tasty:${session.toString.tt}:${index.toString.tt}"

      compile(contextImports(line), tastyProbe(expr, key), onOutput):
        Optional(ReplBridge.fetch[String](session, key.s)).let(_.tt)

  // `/bytecode <code>` disassembles the JVM bytecode of an expression or definition — e.g.
  // `/bytecode def fib(n: Int): Int = if n < 2 then n else fib(n - 1) + fib(n - 2)`. Unlike
  // `/tasty`, this is a pure COMPILE (no macro, no run): the code is compiled into a throwaway
  // wrapper object in the session scope, then `flame.BytecodeRender` reads that class's bytes back
  // through the REPL's classloader (never loading the class) and renders each method — under
  // `Exhibit` as blocks, carried as the outcome's value; under `Inspect` as ANSI text. An expression
  // is wrapped in a method first (so it becomes disassemblable code); a definition that cannot be a
  // method's RHS is then compiled directly. The wrapper is neither run nor added to `history`, so
  // it does not pollute the session — only `index` advances, to keep the object name unique.
  private def bytecode(line: Text)(using Monitor, System, Probate)
  :   Built logs Compiler.Event raises Compiler.Error raises Async.Error =

    Built.Complete:
      val code: Text = line.skip(t"/bytecode".length).trim

      if code == t"" then Outcome.Ran(Nil, Unset, t"Usage: /bytecode <expression or definition>\n")
      else
        given LocalClasspath = classpath
        val name: Text = layout.objectName(index)

        // Compile `body` as the wrapper object's contents, returning the result and its notices.
        def attempt(body: Text): (Compiler.Result, List[Notice]) =
          val source = layout.wrap(index, historyImports(), contextImports(line), body)
          warmCompile(Map(t"$name.scala" -> source))

        // Try the code as an expression (wrapped in a method) first, then as a raw definition.
        val (result, notices) = attempt(t"def bytecodeResult = $code") match
          case (Compiler.Result.Success, ns) => (Compiler.Result.Success, ns)
          case _                           => attempt(code)

        result match
          case Compiler.Result.Success =>
            index += 1
            val resource: Text = t"$name$$.class"
            val none: Outcome = Outcome.Ran(Nil, Unset, t"No bytecode was produced\n")

            render match
              case Repl.Rendering.Exhibit(_) =>
                BytecodeRender.blocks(resource)(using loader).lay(none): (block: Block) =>
                  Outcome.Ran(Nil, ExhibitRender.encode(block), t"")

              case Repl.Rendering.Inspect =>
                BytecodeRender.render(resource)(using loader) match
                  case rendered: Text if rendered.trim != t"" =>
                    Outcome.Ran(Nil, Unset, t"$rendered\n")

                  case _ =>
                    none

          case Compiler.Result.Crash(trace) => Outcome.Crashed(notices, trace)
          case Compiler.Result.Failure      => Outcome.Rejected(notices)


  // The definition/statement path of `evaluate`: a `val`/`var`/`def` is displayed like an
  // auto-named expression (name/value/type, or a `def`'s signature); everything else (imports,
  // `given`/`class`/…, plain statements) keeps its no-output behaviour. Reached directly for a line
  // that can never be an expression (`Repl.neverExpression`), or as the fallback when the
  // expression attempt is rejected.
  private def definitionOrStatement
    ( line: Text, key: Text, context: List[Text], onOutput: Text => Unit )
    ( using Monitor, System, Probate )
  :   (Built^{onOutput}) logs Compiler.Event raises Compiler.Error raises Async.Error =

    given LocalClasspath = classpath

    Repl.definitionKind(line) match
      case (t"val" | t"var", bound: Text) => valDefinition(line, bound, key, context, onOutput)

      case (t"def", defName: Text) =>
        // The signature is computed under the mutex, where the compiler is in use, but only once
        // the line has compiled: a line that fails is not typed a second time just to be
        // rejected. The run itself produces no output for a `def`.
        compile(contextImports(line), line, onOutput)(Unset) match
          case deferred @ Built.Deferred(_) =>
            val shown: Syntax.Imports = semanticImports
            val signature: Text = typed(Repl.defSignature(line, defName, context, shown))
            mapRan(deferred): ran => ran.copy(output = t"$signature\n")

          case complete =>
            complete

      case _ =>
        // The line compiled as a statement; if it introduced imports, remember them now (under
        // the mutex) so every later line re-establishes them, and confirm each on its own line
        // once the statement has run.
        compile(contextImports(line), line, onOutput)(Unset) match
          case deferred @ Built.Deferred(_) =>
            val introduced: List[Text] = importsIn(line)
            imports = (imports + introduced).distinct

            if introduced.nil then deferred else
              val confirmations: List[Text] = introduced.map: (each: Text) =>
                Repl.messages.imported(importClause(each))

              val confirmed: Text = confirmations.join(t"", t"\n", t"\n")

              mapRan(deferred): ran => ran.copy(output = t"${ran.output}$confirmed")

          case complete => complete

  private def evaluate(line: Text, onOutput: Text => Unit)(using Monitor, System, Probate)
  :   (Built^{onOutput}) logs Compiler.Event raises Compiler.Error raises Async.Error =

    given LocalClasspath = classpath

    val key: Text = t"result:${session.toString.tt}:${index.toString.tt}"

    // One attempt at the line, every compile and probe of which sees the earlier lines through
    // `imported`; advice on a missing given is sought only in the `last` attempt there will be.
    def attempt(imported: List[Text], last: Boolean): Built^{onOutput} =
      lineImports = imported
      advisable = last

      // The scope this line sees, for typing the result and for checking name collisions.
      val context: List[Text] =
        ambientImports + (prelude.imports.map(_.tt) + sessionImports).map(unadvised) + imported

      // A definition or declaration can never be an expression: go STRAIGHT to the
      // definition/statement path, skipping the result-type probe and the try-as-expression
      // compile — two whole compiler runs (each re-loading the session's import context) that
      // could only fail at the parser.
      if Repl.neverExpression(line) then definitionOrStatement(line, key, context, onOutput)
      else expressionFirst(line, key, context, onOutput)

    // The line is first given only the earlier lines it mentions (see `historyImports`). Should it
    // be rejected so, it is tried again with them all, exactly as every line once was: so a line
    // is never refused for the want of a wrapper it was not given, and the diagnostics of one
    // that is refused are those of the whole session. Only a line that fails pays for both.
    val (narrow, narrowed) = narrowedImports(line)

    try
      if !narrowed then attempt(narrow, true)
      else attempt(narrow, false) match
        case Built.Complete(_: Outcome.Rejected) => attempt(historyImports(), true)
        case built                               => built
    finally
      lineImports = Unset
      advisable = true

  // The expression-first path of `evaluate` (see there): probe the result type, mint a binding
  // name, and try the line bound as `val <name> = <line>`, falling back to `definitionOrStatement`.
  private def expressionFirst
    ( line: Text, key: Text, context: List[Text], onOutput: Text => Unit )
    ( using Monitor, System, Probate )
  :   (Built^{onOutput}) logs Compiler.Event raises Compiler.Error raises Async.Error =

    given LocalClasspath = classpath

    val result0: Optional[Repl.ResultType] = safely(typed(Repl.resultType(context, line)))
    val tpe:     Optional[Repl.TypeText]   = result0.let(typeText)

    // A line that is just an existing identifier (it type-checks, so it resolves) is echoed under
    // that same name — no fresh `val`, no new numbered result. Otherwise the binding name is the
    // result type's base name, lowercased and made unique in scope (`list`, `list2`, …), falling
    // back to `resN` when no letter-initial type name is available. Collision-checking the name
    // (`freeBindingName`) consults the reflected wrapper members — no compiler run.
    //
    // The name comes from the WIDENED type, not the precise one displayed: a result typed `42` is
    // an `Int` by any other name, and `42` is not one an identifier can be made from.
    val echo: Boolean = result0.present && Repl.isBareIdentifier(line)

    val name: Text =
      if echo then line.trim
      else
        result0.let { r => Repl.baseName(r.widened) }.let(freeBindingName)
        . or(t"res${result.toString.tt}")

    // Try the line as an expression first; anything else fails to parse as `val <name> = …` and
    // falls back to the definition/statement path. A bare identifier is inspected directly
    // (`echoCode`) rather than re-bound.
    val code: Text = if echo then echoCode(name, key, line) else expressionCode(name, key, line)

    val expression: Built^{onOutput} = compile(contextImports(line), code, onOutput, line):
      Optional(ReplBridge.fetch[String](session, key.s)).let(_.tt)

    expression match
      case Built.Complete(_: Outcome.Rejected) =>
        definitionOrStatement(line, key, context, onOutput)

      case Built.Complete(other) =>
        Built.Complete(other)

      case deferred @ Built.Deferred(_) =>
        // An echoed identifier consumes no `resN` number — it introduced no new result. The counter
        // advances now (under the mutex, so a concurrent later line's naming sees it) on a
        // successful compile, whether or not the run ultimately throws.
        if !echo then result += 1

        mapRan(deferred): ran =>
          // A bare EXPRESSION that evaluates to `Unit` shows only its side-effect output — no
          // `resN = () : scala.Unit` noise. A `val`/`var` DEFINITION of `Unit` type is handled by
          // `valDefinition`, which does NOT suppress, so its binding is still confirmed (`x = () :
          // scala.Unit`), matching the Scala REPL's `val x: Unit = ()`.
          val unit: Boolean =
            tpe.let(_.text == t"scala.Unit").or(false) || ran.value.let(_ == t"()").or(false)

          if unit then ran.copy(value = Unset, name = Unset, tpe = Unset)
          else ran.copy(name = name, tpe = tpe)

  // Displays a `val`/`var` definition like an auto-named expression: the definition is compiled (so
  // the binding persists in the session) with an appended inspection of its value, then shown as
  // `name = value : type`. A `lazy val` is NOT inspected — that would force it — so only its name
  // and type are shown. The type comes from typechecking `{ <definition>; <name> }` (never run).
  private def valDefinition
    ( line: Text, bound: Text, key: Text, context: List[Text], onOutput: Text => Unit )
    ( using Monitor, System, Probate )
  :   (Built^{onOutput}) logs Compiler.Event raises Compiler.Error raises Async.Error =

    given LocalClasspath = classpath

    // The type is probed under the mutex, but only once the definition has compiled: a line that
    // fails is not typed a second time just to be rejected.
    def tpe: Optional[Repl.TypeText] =
      safely(typed(Repl.resultType(context, t"{ $line\n$bound }"))).let(typeText)

    val lazyVal: Boolean =
      line.trim.cut(t" ").keep { word => word != t"val" && word != t"var" }.has(t"lazy")

    if lazyVal then
      compile(contextImports(line), line, onOutput)(Unset) match
        case deferred @ Built.Deferred(_) =>
          val shown: Text = tpe.let { each => t": ${each.plain}" }.or(t"")
          mapRan(deferred): ran => ran.copy(output = t"$bound$shown\n")

        case complete =>
          complete
    else
      val inspectedLines: List[Text] = line :: renderInto(bound, key)
      val inspected: Text = inspectedLines.join(t"\n")

      val built: Built^{onOutput} =
        compile(contextImports(line), inspected, onOutput, line):
          Optional(ReplBridge.fetch[String](session, key.s)).let(_.tt)

      built match
        case deferred @ Built.Deferred(_) =>
          val shown: Optional[Repl.TypeText] = tpe
          mapRan(deferred): ran => ran.copy(name = bound, tpe = shown)

        case complete =>
          complete

  // The prelude's pickled definitions and binding accessors are recompiled once,
  // as the first object (`rs$line$0`), straight from TASTy — preserving the
  // original types rather than re-rendering them as source. Later lines see its
  // members via the history import. Imports create no members, so they are
  // re-injected into every line instead.
  private def ensureSeeded()(using Monitor, System, Probate)
  :   Optional[Outcome] logs Compiler.Event raises Compiler.Error raises Async.Error =

    if seeded || prelude.seedTasty.nil then Unset
    else
      seeded = true
      val name:   Text       = layout.objectName(index)

      val errors: List[Text] =
        ReplModuleCompiler.compile(classpath)(name, out.encode)(prelude.seedTasty)

      if errors.nil then
        index += 1
        record(name, Unset)
        Outcome.Ran(Nil, Unset, t"")
      else
        Outcome.Rejected(errors.map(Notice(Compiler.Importance.Error, t"<seed>", _, Unset)))

  // The tokens of an import statement after the `import` keyword — the form the user sees and
  // names when removing it. `importKey` canonicalises for matching (whitespace ignored).
  private def importClause(statement: Text): Text = statement.trim.chomp(t"import ").trim

  private def importKey(text: Text): Text = importClause(text).filter(!_.whitespace)

  // `/unimport <tokens>` removes an earlier persistent import, named by the same tokens it was
  // imported with (e.g. `import soundness.*` → `/unimport soundness.*`); with no argument it
  // lists the removable imports. Only the user's own imports are removable, not the prelude's.
  private def unimport(line: Text): Outcome =
    val arg: Text = line.trim.skip(t"/unimport".length).trim

    if arg == t"" then
      if imports.nil then Outcome.Ran(Nil, Unset, t"No imports to remove\n")
      else
        val listing = imports.map { (each: Text) => t"  ${importClause(each)}" }.join(t"\n")
        Outcome.Ran(Nil, Unset, t"Imports in scope (remove with /unimport <tokens>):\n$listing\n")
    else
      val (removed, kept) = imports.partition(importKey(_) == importKey(arg))

      if removed.nil then Outcome.Ran(Nil, Unset, t"No matching import to remove: $arg\n")
      else
        imports = kept
        Outcome.Ran(Nil, Unset, t"Removed import: ${importClause(arg)}\n")

  // The `on`/`off` word of a `/set`/`/language <name> [on|off]` line — defaulting to on when
  // omitted.
  private def enabledBy(rest: List[Text]): Boolean = rest match
    case value :: _ => !(value.lower == t"off" || value.lower == t"false")
    case _          => true

  // `/set <name> [on|off]` toggles a compiler setting for every subsequent line (no argument = on);
  // `/set` with no name lists the compiler settings (plus `async`) and their state. `async` is a
  // plain session toggle, not a compiler flag, so it is handled here rather than in the shared
  // `toggle`.
  private def set(line: Text)(using System, Probate): Outcome =
    line.cut(t" ").filter(_ != t"") match
      case _ :: t"async" :: rest =>
        asyncMode = enabledBy(rest)
        Outcome.Ran(Nil, Unset, t"${Repl.messages.toggled(t"async", asyncMode)}\n")

      case _ :: name :: rest => toggle(Kind.Set, t"setting", name, rest)

      case _ =>
        val asyncMark: Text = if asyncMode then t"on " else t"off"

        val async: Text =
          t"  [$asyncMark] async — evaluate submissions asynchronously (slow results arrive later)"

        val listing: Text = (async :: settingLines(Kind.Set, experimentalOn = true)).join(t"\n")
        Outcome.Ran(Nil, Unset, t"Compiler settings (/set <name> [on|off]):\n$listing\n")

  // `/language <name> [on|off]` toggles an `import language.*` feature; `/language` with no name
  // lists the plain features always and the experimental ones once `/set experimental` is on.
  private def language(line: Text)(using System, Probate): Outcome =
    line.cut(t" ").filter(_ != t"") match
      case _ :: name :: rest => toggle(Kind.Language, t"language feature", name, rest)

      case _ =>
        val expOn = enabledSettings.has(t"experimental")

        val note: Text =
          if expOn then t"" else t"\n  (more become available after `/set experimental`)"

        val features: Text = settingLines(Kind.Language, expOn).join(t"\n")
        Outcome.Ran(Nil, Unset, t"Language features (/language <name> [on|off]):\n$features$note\n")

  // Toggles the setting of `kind` named `name`, gating experimental language features on
  // `experimental` being enabled; `label` names the category for the messages.
  private def toggle(kind: Kind, label: Text, name: Text, rest: List[Text])(using System, Probate)
  :   Outcome =

    Repl.settings.seek { setting => setting.kind == kind && setting.name == name } match
      case setting: Repl.Setting if setting.experimental && !enabledSettings.has(t"experimental") =>
        val message = t"$name is experimental — enable it first with `/set experimental`\n"
        Outcome.Ran(Nil, Unset, message)

      case setting: Repl.Setting =>
        val enable: Boolean = enabledBy(rest)

        enabledSettings =
          if enable then enabledSettings + Set(name) else enabledSettings.except(Set(name))

        reprime()
        Outcome.Ran(Nil, Unset, t"${Repl.messages.toggled(name, enable)}\n")

      case _ =>
        val expOn = enabledSettings.has(t"experimental")

        val known: Text =
          Repl.settings
          . filter: s => s.kind == kind && (!s.experimental || expOn)
          . map(_.name)
          . join(t", ")

        Outcome.Ran(Nil, Unset, t"Unknown $label: $name (known: $known)\n")

  // The `[on|off] name — description` lines for the settings of `kind` (experimental ones only when
  // `experimentalOn`), for the no-argument `/set` / `/language` listings.
  private def settingLines(kind: Kind, experimentalOn: Boolean): List[Text] =
    Repl.settings
    . filter: (setting: Repl.Setting) =>
        setting.kind == kind && (!setting.experimental || experimentalOn)

    . map: (setting: Repl.Setting) =>
        val mark: Text = if enabledSettings.has(setting.name) then t"on " else t"off"
        t"  [$mark] ${setting.name} — ${setting.description}"

  // The path (or URL) text of a classpath entry, for the `/classpath` listing.
  private def classpathEntryText(entry: Classpath.Entry): Text = entry match
    case Classpath.Entry.Directory(path) => path
    case Classpath.Entry.Jar(path)       => path
    case Classpath.Entry.Url(url)        => url
    case Classpath.Entry.JavaRuntime     => t"[java runtime]"

  // `/classpath` lists every entry on the REPL's current classpath — the base classpath (the scala
  // library, soundness, …) plus any JARs or directories added with `/classload`.
  private def showClasspath(using System): Outcome =
    val entries: List[Text] = classpath.entries.map(classpathEntryText)
    val listing: Text = entries.map { (each: Text) => t"  $each" }.join(t"\n")
    Outcome.Ran(Nil, Unset, t"Classpath (${entries.size.toString.tt} entries):\n$listing\n")

  // `/classload <file>` adds a JAR file or a directory to the classpath — for BOTH the compiler (so
  // a later line can `import` from it and type-check against it) and the run-time classloader (so
  // the loaded code can use it). A relative path is resolved against the process working directory
  // (as its tab-completion offers), then canonicalised. A name ending in `.jar`/`.zip` is recorded
  // as a JAR, anything else as a directory (the run-time URL is classified by the filesystem
  // regardless, so the label is only cosmetic). Re-adding an entry is a no-op.
  private def classload(line: Text)(using System, Probate): Outcome =
    val arg: Text = line.trim.skip(t"/classload".length).trim

    if arg == t"" then Outcome.Ran(Nil, Unset, t"Usage: /classload <jar-file-or-directory>\n")
    else
      // Resolve a relative path against the process working directory, then canonicalise (`.`/`..`
      // and symlinks), so a bare `lib.jar` works — matching what `/classload` tab-completion offers
      // — and `/classpath` shows a stable absolute path.
      val cwd: Text = safely(System.properties.user.dir()).or(t"/")
      val raw: Text = if arg.starts(t"/") then arg else t"$cwd/$arg"
      // `Path` decoding normalizes `.`/`..` segments itself, so the path is canonicalized by
      // parsing it rather than by asking the JVM.
      val resolved: Text = safely(raw.as[Path on Linux].encode).or(raw)

      val invalid = Outcome.Ran(Nil, Unset, t"'$arg' is not a valid path\n")

      safely(resolved.as[Path on Linux]).lay(invalid): path =>
        if !path.existent() then
          Outcome.Ran(Nil, Unset, t"No such file or directory: ${path.encode}\n")
        else
          val entry: Classpath.Entry.Directory | Classpath.Entry.Jar =
            if path.encode.ends(t".jar") || path.encode.ends(t".zip")
            then Classpath.Entry.Jar(path.encode)
            else Classpath.Entry.Directory(path.encode)

          if extraEntries.has(entry) then
            Outcome.Ran(Nil, Unset, t"Already on the classpath: ${path.encode}\n")
          else
            extraEntries = extraEntries :+ entry
            replLoader.append(entry.javaUrl)  // make it visible to already-running code too
            completionCache(_.clear())        // the set of resolvable names has changed
            reifierCache = Unset              // rebuild the diagnostics reifier for the classpath
            importsCache = Unset              // its exports resolve against the classpath too
            exportsCache = Unset
            reprime()
            Outcome.Ran(Nil, Unset, t"Added to the classpath: ${path.encode}\n")

  // `/context` lists every import currently in scope — the prelude's baseline imports plus the
  // ones the user has added — so the session's namespace can be inspected without changing it.
  private def showContext: Outcome =
    val all = prelude.imports.map(_.tt) + imports

    if all.nil then Outcome.Ran(Nil, Unset, t"No imports in scope\n")
    else
      val listing = all.map { (each: Text) => t"  import ${importClause(each)}" }.join(t"\n")
      Outcome.Ran(Nil, Unset, t"Imports in scope:\n$listing\n")

  // Compiles `line` — committing session state (`index`, `history`, `imports`, `result`, seeding,
  // settings) — and returns the run DEFERRED (`Built`), so `react` can hold the compiler mutex only
  // for this phase and execute the object load off it. `onOutput` streams the run's stdout.
  private def build(line: Text, onOutput: Text => Unit)(using Monitor, System, Probate)
  :   (Built^{onOutput}) logs Compiler.Event raises Compiler.Error raises Async.Error =

    // A submission can change the session scope (a new definition, import, or `/set`), so any
    // cached member lists may be stale; drop them.
    completionCache(_.clear())
    pendingAdvice = Unset

    def lineOutcome: Built^{onOutput} =
      if line.trim.starts(t"/unimport") then Built.Complete(unimport(line.trim))
      else if line.trim.starts(t"/set") then Built.Complete(set(line.trim))
      else if line.trim.starts(t"/language") then Built.Complete(language(line.trim))
      else if line.trim == t"/context" then Built.Complete(showContext)
      else if line.trim.starts(t"/classpath") then Built.Complete(showClasspath)
      else if line.trim.starts(t"/classload") then Built.Complete(classload(line.trim))
      else if line.trim.starts(t"/tasty") then tasty(line.trim, onOutput)
      else if line.trim.starts(t"/bytecode") then bytecode(line.trim)
      else if line.trim == t"/interrupt" then
        val (lines, left) = interrupt()
        Built.Complete(Outcome.Ran(Nil, Unset, t"${Repl.messages.interrupting(lines, left)}\n"))
      else evaluate(line, onOutput)

    ensureSeeded().lay(lineOutcome):
      case _: Outcome.Ran => lineOutcome
      case failure        => Built.Complete(failure)

  // Compiles AND runs `line` synchronously, returning its final `Outcome`. Used by in-process
  // callers (and the test suite) that want the fused result; `react` instead splits the two phases
  // to run off the mutex. Single-threaded callers need no mutex.
  def interpret(line: Text)(using Monitor, System, Probate)
  :   Outcome logs Compiler.Event raises Compiler.Error raises Async.Error =

    build(line, _ => ()) match
      case Built.Complete(outcome) => outcome
      case Built.Deferred(run)     => run()

  // Tab completions at character `offset` in `code`, from the typechecked engine, computed
  // under the compiler mutex (the shared compiler is not reentrant). Public so in-process
  // front-ends (the web server) can request completions directly, like `complete` does for
  // the socket protocol. A keyword candidate inserts a trailing SPACE — a keyword is almost
  // always followed by more (`val `, `import `, `match `), so this saves a keystroke. It is
  // applied HERE, at the front-end entry point, so `keywordCompletions` keeps returning the bare
  // keyword names its direct callers (and tests) rely on.
  def completionsAt(code: Text, offset: Int)(using Monitor, System, Probate)
  :   List[Repl.CompletionItem] logs Compiler.Event =

    val ticket: Long = completionTickets.incrementAndGet()

    completionItems(code, offset, ticket).map: (item: Repl.CompletionItem) =>
      if item.kind == t"keyword" then item.copy(name = t"${item.name} ") else item

  // A completion's turn at the compiler (see `completionTickets`): it waits while a submission
  // is pending, then compiles under `mutex` unless a later completion has superseded it.
  private def probe(ticket: Long)(block: => List[Repl.CompletionItem]): List[Repl.CompletionItem] =
    def stale: Boolean = completionTickets.get != ticket
    while pendingSubmissions.get > 0 && !stale do jl.Thread.sleep(10)
    if stale then Nil else mutex(if stale then Nil else block)

  private def completionItems(code: Text, offset: Int, ticket: Long)(using Monitor, System, Probate)
  :   List[Repl.CompletionItem] logs Compiler.Event =

    // `/unimport <tokens>` completes against the imports currently in scope, so the user can pick
    // the one to remove; `/tasty <expr>` and `/bytecode <code>` complete their ARGUMENT as ordinary
    // Scala (the command prefix is stripped and the offset shifted, so member/keyword completion
    // behaves as on a normal line — the client's token-based insertion keeps the command prefix);
    // other `/`-command lines complete against the engine's known commands, not the Scala compiler.
    val exprHead: Optional[Text] =
      List(t"/tasty ", t"/bytecode ").seek: (prefix: Text) => code.starts(prefix)

    if code.trim.starts(t"/unimport") then
      val arg = code.trim.skip(t"/unimport".length).trim

      imports.filter { (each: Text) => importClause(each).starts(arg) }.map: (each: Text) =>
        Repl.CompletionItem(t"/unimport ${importClause(each)}", t"command", t"")

    // `/language <partial>` completes its argument against the session's available features — the
    // plain ones always, the experimental ones only once `experimental` is on (SESSION-aware,
    // unlike the static `slashCommands`). The partial is the token being typed after the `/language
    // ` prefix.
    else if code.starts(t"/language ") then
      val partial = code.keep(offset).cut(t" ").last
      Repl.languageCompletions(partial, enabledSettings.has(t"experimental"))

    // `/classload <partial>` completes its argument against the filesystem (see
    // `classloadCompletions`). The partial is the path typed after the `/classload ` prefix, up to
    // the cursor.
    else if code.starts(t"/classload ") then
      val partial = code.keep(offset).skip(t"/classload ".length.min(offset))
      Repl.classloadCompletions(partial)

    else
      exprHead match
        case head: Text =>
          scalaCompletions(code.skip(head.length), (offset - head.length).max(0), ticket)

        case _ =>
          // Up to the cursor, untrimmed: the space after `/set` is what selects its subcommands.
          if code.starts(t"/") then Repl.slashCompletions(code.keep(offset))
          else if code.trim.starts(t"/") then Repl.slashCompletions(code.trim)
          else scalaCompletions(code, offset, ticket)

  // Ordinary Scala completions at `offset` in `code`: member selection (`expr.partial`), infix
  // (`expr partial`, plus `match`), or — at a bare position — the syntactic keywords merged with
  // the compiler's name/definition completions. Split out of `completionsAt` so `/tasty <expr>`
  // can reuse it on the stripped expression.
  private def scalaCompletions(code: Text, offset: Int, ticket: Long)
    ( using Monitor, System, Probate )
  :   List[Repl.CompletionItem] logs Compiler.Event =

    given LocalClasspath = classpath

    // The scope a compiled line would see: the prelude's and the user's persistent imports,
    // plus the prior wrapper objects' members and givens (as `import rs$line$N.{given, *}`).
    val persistent: List[Text] =
      ambientImports + (prelude.imports.map(_.tt) + sessionImports).map(unadvised)

    def context: List[Text] = persistent + historyImports()

    // The full member list of `expr.`, compiled ONCE and cached under the base, so typing
    // further member characters (or backspacing) costs no recompilation. The base's type is
    // fixed within a line; the cache is cleared on the next submission (`interpret`). Shared
    // by member selection (`expr.partial`) and infix completion (`expr partial`).
    def members(base: Text): List[Repl.CompletionItem] =
      completionCache(_.probe(base, Unset)).or:
        val shown: Syntax.Imports = semanticImports

        def under(imported: List[Text]): List[Repl.CompletionItem] =
          safely(typed(Repl.complete(persistent + imported, base, base.length, shown))).or(Nil)

        // The receiver is typed with the earlier lines it mentions (see `historyImports`), and
        // with them all only if that finds nothing; a bare position, below, must see them all,
        // since any name of the session may be what is being typed.
        val (narrow, narrowed) = narrowedImports(base)
        val found: List[Repl.CompletionItem] = under(narrow)

        val items: List[Repl.CompletionItem] =
          if found.nil && narrowed then under(historyImports()) else found

        completionCache(_.put(base, items))
        items

    harlequin.Fragment.memberBase(code, offset) match
      case (base: Text, prefix) =>
        probe(ticket)(members(base)).filter(_.name.starts(prefix))

      case _ =>
        harlequin.Fragment.infixBase(code, offset) match
          // A value followed by a space: offer the receiver's methods (usable infix) plus the
          // `match` keyword (only ever offered here, i.e. after a trailing space).
          case (base: Text, prefix) =>
            val matched  = probe(ticket)(members(base)).filter(_.name.starts(prefix))
            val keyword  = Repl.CompletionItem(t"match", t"keyword", t"")
            val matchKw  = if t"match".starts(prefix) then List(keyword) else Nil

            matchKw + matched

          // Otherwise prepend the keywords valid at this position (the compiler offers none)
          // to its name/definition completions. When prophesy reports that the grammar expects
          // a FRESH NAME here (`val x…`, `def na…`), the compiler's name completions are noise:
          // offer only the keywords, and skip the (mutex'd) compile entirely.
          case _ =>
            val (keywords, binding) = Repl.keywordCompletions(code, offset)

            if binding then keywords
            else
              val shown: Syntax.Imports = semanticImports

              // Typed within the probe: under `mutex`, as `typed` must be called, and not at all
              // when a later completion has already superseded this one.
              keywords + probe(ticket):
                safely(typed(Repl.complete(context, code, offset, shown))).or(Nil)

  // Typecheck-highlights, compiles, and runs `code`, returning a `Reply` with the highlighting, the
  // result value, its rendered type, and any diagnostics. Only COMPILATION and the session-state
  // updates hold `mutex` (the shared compiler is not reentrant and the state is mutable) — the
  // object load is run OUTSIDE it, so an independent later submission can compile and run while
  // this one is still executing. A later line that depends on this one blocks, on first use, on the
  // JVM's class-initialization lock for this line's wrapper object. Shared by the socket protocol
  // (`submit`, which encodes the reply) and by in-process front-ends (e.g. the web server).
  // `onOutput` (async mode) receives each chunk of the run's stdout as it appears, so a front-end
  // can stream it; the chunk is still captured and returned in the reply's `output` as usual.
  //
  // `onPush` receives what is pushed ahead of the reply, or after it. A line that fails to compile
  // is announced by a `Diagnosing` the moment the failure is known, since rendering its
  // diagnostics may take a while. A line that fails for want of a given is answered with
  // Soundness's advice on it (see `pendingAdvice`), which takes seconds to find. Without `onPush`
  // the reply waits for it; with it, the reply is the plain rejection at once, preceded by an
  // `Advising` and followed, when the advice is in, by an `Advised`.
  def react
    ( id:       Int,
      code:     Text,
      onOutput: Text => Unit                 = _ => (),
      onPush:   Optional[Repl.Reply => Unit] = Unset )
    ( using Monitor, System, Probate )
  :   Repl.Reply logs Compiler.Event =

    given LocalClasspath = classpath

    // The line's own highlighting is typed apart from the session — as a source of the session,
    // the definitions it makes at the top level would stay in the session's scope — and so with a
    // compiler of its own, which is why it runs alongside the build rather than ahead of it.
    // A `/`-command is not Scala: its tokens are the command word and its parameters, as the
    // front-ends decorate it while it is typed, and no highlighter runs for it.
    val command: Boolean = code.trim.starts(t"/")
    val highlighted: Repl.Cell[Optional[List[Repl.Token]]] = Repl.Cell(Unset)

    val highlighter: Optional[Thread] =
      if command then Unset else
        val path: LocalClasspath = classpath

        val runnable: Runnable = caps.unsafe.unsafeAssumePure: () =>
          val highlighter = highlighting.typecheckedScala(using scalac, path)
          highlighted.value = safely(Repl.highlight(code)(using highlighter))

        val created = Thread(null, runnable, "flame-highlight", Warm.stackSize)
        created.setDaemon(true)
        created.start()
        created

    lazy val tokens: List[Repl.Token] =
      if command then Blocks.command(code)
      else
        highlighter.let(_.join())
        highlighted.value.or(Repl.tokenize(code))

    // Whatever escaped the compile or the run that `safely` (which catches only `Exception`s) and
    // the run's own guards did not — a `StackOverflowError` in scalac, say — so that the fallback
    // reply can name it: a submission must ALWAYS be answered, under its own id, or the front-end's
    // entry for it stays pending forever and, over the socket, the client never settles.
    val failure: Repl.Cell[Optional[Throwable]] = Repl.Cell(Unset)

    def unprocessed: Repl.Reply.Failed =
      val reason: Text = failure.value.lay(t""): error => t": ${error.toString.tt}"
      val cause: fulminate.Bolt = failure.value.lay(fulminate.Bolt.Uncoded)(FlameBolts.of(_))
      val bolt: fulminate.Bolt = FlameBolts(FlameBolts.core, 1, 1).carrying(cause)
      Repl.failed(id, bolt, t"the input could not be processed$reason")

    // Compile under the mutex (counted as pending, so completions stand aside); run the deferred
    // load off it.
    val advice: Repl.Cell[Optional[Seeking]] = Repl.Cell(Unset)

    val outcome: Optional[Outcome] =
      try
        safely:
          val built: Built^{onOutput} =
            pendingSubmissions.incrementAndGet()

            try
              mutex:
                seekAdvice = true
                interruptible = true

                try
                  val built = build(code, onOutput)
                  advice.value = pendingAdvice
                  built
                finally
                  seekAdvice = false
                  interruptible = false
                  pendingAdvice = Unset
            finally pendingSubmissions.decrementAndGet()

          built match
            case Built.Complete(result) => result
            case Built.Deferred(run)    => run()
      catch case error: Throwable =>
        failure.value = error
        Unset

    val push: Optional[Repl.Reply -> Unit] = caps.unsafe.unsafeAssumePure(onPush)

    // The line has failed, which the front-end can show before the diagnostics are ready.
    outcome match
      case _: Outcome.Rejected | _: Outcome.Crashed =>
        push.let { push => safely(push(Repl.Reply.Diagnosing(id))) }

      case _ =>
        ()

    // Under `Exhibit`, the reply carries the result as blocks (the value from its exhibit, the
    // output by stream, the diagnostics, a stack trace) and the text fields stay empty; under
    // the text renderings the reverse, so the reifier runs once either way.
    val exhibiting: Boolean = render match
      case Repl.Rendering.Exhibit(_) => true
      case _                         => false

    val ansi: Boolean = render match
      case Repl.Rendering.Exhibit(ansi) => ansi
      case _                            => true

    def noticeBlocks(notices: List[Notice]): List[Block] =
      if !exhibiting || notices.nil then Nil else reifierLock:
        val reifier: Optional[delicious.Reifier] =
          if notices.exists(_.markup.present) then semanticReifier else Unset

        given Syntax.Imports = semanticImports
        SemanticRender.blocks(notices, reifier)

    def diagnosticsText(notices: List[Notice]): Text =
      if exhibiting then t"" else renderDiagnostics(notices)

    // Rendering the outcome resolves classes through `loader` (the stack trace, the semantic
    // reifier) and decodes the exhibited value, any of which may throw an `Error` no guard above
    // sees; the reply then says so rather than never arriving.
    try outcome.lay(unprocessed):
      case Outcome.Ran(notices, value, output, name, tpe) =>
        // `evaluate` has already chosen the binding name/type and suppressed the value of a bare
        // `Unit` EXPRESSION (a `Unit` `val`/`var` definition keeps its binding, so it still shows).
        // The tokens carry the spans of any warnings, for the front-end to underline.
        val (plain, spans) = Repl.segments(output)

        val blocks: List[Block] =
          if !exhibiting then Nil
          else
            val result = Blocks.result(name, value.let(ExhibitRender.decode(_)), tpe)
            Blocks.output(plain, spans, ansi) + noticeBlocks(notices) + result

        Repl.Reply.Ran
          ( id,
            if exhibiting then Unset else value,
            plain,
            tpe,
            name,
            diagnosticsText(notices),
            Repl.mark(tokens, notices),
            spans,
            Blocks.encode(blocks) )

      case Outcome.Rejected(notices) =>
        // The tokens carry the errors' spans, mapped into the line's own coordinates by `compile`.
        def rejected(notices: List[Notice]): Repl.Reply.Rejected =
          val blocks: Text = Blocks.encode(noticeBlocks(notices))
          Repl.Reply.Rejected(id, diagnosticsText(notices), Repl.mark(tokens, notices), blocks)

        val advising: Optional[Seeking] = advice.value

        advising.lay(rejected(notices)): seeking =>
          push.lay(rejected(seeking.await().or(notices))): push =>
            safely(push(Repl.Reply.Advising(id)))

            seeking.deliver: found =>
              val advised: List[Notice] = found.or(notices)
              val blocks: Text = Blocks.encode(noticeBlocks(advised))
              val marked = Repl.mark(tokens, advised)
              push(Repl.Reply.Advised(id, diagnosticsText(advised), marked, blocks))

            rejected(notices)

      case Outcome.Threw(_, error, output) =>
        // Render the exception's (trimmed) stack trace as a coloured teletype listing, rather than
        // just its `toString`, so a thrown error surfaces where it came from. A stack trace carries
        // no interpolated types, so it needs no semantic rendering; under `Exhibit` it becomes a
        // block.
        val (plain, spans) = Repl.segments(output)

        // A line that was interrupted threw nothing of its own: it is answered with a notice of
        // that, and no stack trace.
        val interruption: Optional[Text] = error match
          case error: Repl.Interrupted => Optional(error.getMessage).let(_.tt)
          case _                       => Unset

        if interruption.present then
          val message: Text = interruption.or(t"")

          if exhibiting then
            val notice: Block =
              Block.Notice(pyrocosm.Tone.Warning, Unset, List(Block.paragraph(message)))
            val blocks: List[Block] = Blocks.output(plain, spans, ansi) + List(notice)
            Repl.Reply.Threw(id, plain, t"", tokens, spans, Blocks.encode(blocks))
          else
            Repl.Reply.Threw(id, plain, message, tokens, spans)
        else if exhibiting then
          val trace: StackTrace = StackTraceRender.trimmed(error)(using loader)
          val blocks: List[Block] = Blocks.output(plain, spans, ansi) + List(Blocks.trace(trace))
          Repl.Reply.Threw(id, plain, t"", tokens, spans, Blocks.encode(blocks))
        else
          val trace: Text = StackTraceRender.render(error)(using loader)
          val rendered: Text = trace
          Repl.Reply.Threw(id, plain, rendered, tokens, spans)

      case Outcome.Crashed(notices, _) =>
        val blocks: Text = Blocks.encode(noticeBlocks(notices))
        Repl.Reply.Crashed(id, diagnosticsText(notices), tokens, blocks)

    catch case error: Throwable =>
      val bolt: fulminate.Bolt = FlameBolts(FlameBolts.core, 1, 2).carrying(FlameBolts.of(error))
      Repl.failed(id, bolt, t"the result could not be rendered: ${error.toString.tt}")
