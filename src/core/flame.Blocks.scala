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

import anticipation.*
import contingency.*
import denominative.*
import proscenium.dysasymptotics.linearSize
import digression.*
import gossamer.*
import hieroglyph.codepages.utf8Codepage
import pyrocosm.exhibit
import pyrocosm.{Block, Inline, Language, Token, Tone}
import rudiments.*
import spectacular.*
import stratiform.*
import symbolism.*
import turbulence.*
import vacuous.*

// The REPL's replies as Pyrocosm's semantic blocks: tokens with their marks as code with
// notes, captured output by stream, the result line, a stack trace. What a reply *is*; how it
// looks belongs to the frontends.
object Blocks:
  // The model's accents are harlequin's, which the wire's accent names spell in lower case.
  def token(token: Repl.Token): Token =
    val accent: Token.Accent = Token.Accent.parse(token.accent)

    val role: Optional[Token.Role] = token.role.let: (role: Text) =>
      if role == t"binding" then Token.Role.Binding else Token.Role.Usage

    Token(token.text, accent, role, hint = token.tpe.let(address(token.text, _)))

  // What a token of code names, if its type says: a token is a name's own mention when its
  // type is exactly what it names — a type's token, an object's, or the head of an applied
  // type — as Fuel links the code of its samples. `tpe` is the type in full
  // (`scala.collection.immutable.List[scala.Int]`, `xylophone.Xml.type`), and the address is
  // its head, where that is a plain path whose last name is the token's text.
  def address(text: Text, tpe: Text): Optional[Text] =
    val head: Text = tpe.cut(t"[").head
    val path: Text = if head.ends(t".type") then head.chomp(t".type", Rtl) else head
    val plain: Boolean = path.s.forall: (char: Char) =>
      identifier(char) || char == '.' || char == '#'


    if plain && text != t"" && (path.ends(t".$text") || path.ends(t"#$text")) then path else Unset

  private def identifier(char: Char): Boolean = char.isLetterOrDigit || char == '_' || char == '$'

  // A rendered type as tokens: each name in it which `names` knows is a token of its own,
  // hinting at its address, and whatever lies between is as it was. A string literal's
  // content is not a name, whatever it spells.
  def named(text: Text, names: Map[Text, Text]): List[Token] =
    val source: String = text.s
    var tokens: List[Token] = Nil
    var start: Int = 0      // where the run of text not yet made a token begins
    var index: Int = 0
    var quoted: Boolean = false

    def flush(end: Int): Unit =
      if end > start then
        tokens = Token(source.substring(start, end).nn.tt, Token.Accent.Typal) :: tokens

    while index < source.length do
      val char: Char = source.charAt(index)

      if char == '"' then
        quoted = !quoted
        index += 1
      else if quoted || !identifier(char) then index += 1
      else
        var end: Int = index
        while end < source.length && identifier(source.charAt(end)) do end += 1
        val word: Text = source.substring(index, end).nn.tt

        names.at(word).let: (address: Text) =>
          flush(index)
          tokens = Token(word, Token.Accent.Typal, hint = address) :: tokens
          start = end

        index = end

    flush(source.length)
    tokens.reverse

  // A `/`-command line: the command word, then its parameters.
  def command(line: Text): List[Repl.Token] =
    line.where(_ == ' ').lay(List(Repl.Token(line, t"command", Unset))): space =>
      List(Repl.Token(line.keep(space.n0), t"command", Unset),
           Repl.Token(line.skip(space.n0), t"unparsed", Unset))

  // The tokens as a code block: lines split at the newline tokens `Repl.project` inserts, and
  // every marked token a note on its line (an error span erroneous, a warning cautionary).
  def code(tokens: List[Repl.Token]): Block.Code =
    // Three accumulators built in reverse and turned round as they are drained: the completed
    // lines, the notes gathered across all of them, and the tokens of the line in hand.
    var lines: List[Block.Line] = Nil
    var notes: List[Block.Note] = Nil
    var current: List[Token] = Nil
    var line: Int = 0
    var column: Int = 0

    def flush(): Unit =
      lines = Block.Line(current.reverse) :: lines
      current = Nil

    tokens.each: (token: Repl.Token) =>
      token.text.lines.each: ordinal ?=>
        part =>
          if ordinal != Prim then
            flush()
            line += 1
            column = 0

          if part != t"" then
            current = Blocks.token(token.copy(text = part)) :: current

            token.mark.let: (mark: Text) =>
              val style =
                if mark == Repl.warningMark then Block.Note.Style.Caution
                else Block.Note.Style.Erroneous

              notes = Block.Note(line, column, column + part.length, style) :: notes

            column += part.length

    flush()

    // An unclosed string is a string to the end of its line, not what the scanner recovered
    // from its missing quote with.
    val closed: List[Block.Line] =
      lines.reverse.map: (line: Block.Line) => Block.Line(Token.closeStrings(line.tokens))

    Block.Code(Language.Scala, closed, notes.reverse)

  // The code shifted right by `columns`: a run of spaces before every line, and its notes moved
  // with it. A transcript entry keeps the column its line was typed at, past the prompt marker.
  def indented(code: Block.Code, columns: Int): Block.Code =
    val space: Token = Token.plain(t" "*columns)

    val lines: List[Block.Line] = code.lines.map: (line: Block.Line) =>
      Block.Line(space :: line.tokens)

    val notes: List[Block.Note] = code.notes.map: (note: Block.Note) =>
      note.copy(start = note.start + columns, end = note.end + columns)

    Block.Code(code.language, lines, notes)

  // An import's confirmation, `imported foo.*`: the word as an information message, the clause
  // as code, behind a neutral band.
  def imported(clause: Text): Block =
    val word: Inline = Inline.Emphasis(List(Inline.Toned(Tone.Info, Inline.text(t"imported"))))
    val code: Inline = Inline.Snippet(Language.Scala, Repl.tokenize(clause).map(token))
    Block.Notice(Tone.Muted, Unset, List(Block.Paragraph(List(word, Inline.Textual(t" "), code))))

  // A setting's confirmation, `experimental enabled`: the name as code, the state as an
  // information message, behind a neutral band.
  def toggled(name: Text, enabled: Boolean): Block =
    val code: Inline = Inline.Snippet(Language.Scala, List(Token(name, Token.Accent.Term)))
    val state: Text = if enabled then t"enabled" else t"disabled"
    val word: Inline = Inline.Emphasis(List(Inline.Toned(Tone.Info, Inline.text(state))))
    Block.Notice(Tone.Muted, Unset, List(Block.Paragraph(List(code, Inline.Textual(t" "), word))))

  // An engine's one-line message as a notice: an import's or a setting's confirmation in its
  // own form, any other behind the same neutral band.
  private def message(line: Text): Block =
    Repl.messages.importedClause(line).let(imported(_))
    . or(Repl.messages.toggledSetting(line).let { (name, enabled) => toggled(name, enabled) })
    . or(Block.Notice(Tone.Muted, Unset, List(Block.paragraph(line))))

  // The marks alone, as notes by line, for a field's decoration.
  def marks(tokens: List[Repl.Token]): List[Block.Note] = code(tokens).notes

  // Captured output as blocks: each span of standard output or error verbatim behind its
  // gutter; whatever lies between the spans (the engine's own messages) as preformatted text,
  // stripped of ANSI when the medium cannot show it.
  def output(plain: Text, spans: List[Repl.OutputSpan], ansi: Boolean): List[Block] =
    var blocks: List[Block] = Nil
    var at: Int = 0

    // A message ends in a newline, which is not a line of its own. A lone line is a
    // confirmation, shown as a notice; among several (a listing), an import's confirmation is a
    // notice of its own and the lines between are preformatted text.
    def gap(text: Text): Unit =
      val shown: Text = if ansi then text else SemanticRender.stripAnsi(text)

      // Whether there is anything to show does not depend on the medium, so that a reply has
      // as many blocks of output in one as in another (`parts` counts them).
      if SemanticRender.stripAnsi(text).trim != t"" then
        val lines: List[Text] = shown.lines.skip(_ == t"", Rtl)
        var plain: List[Text] = Nil  // the preformatted lines in hand, in reverse

        def flushPlain(): Unit =
          if !plain.nil then
            val shown: List[Block.Line] = plain.reverse.map: (line: Text) =>
              Block.Line(if line == t"" then Nil else List(Token.plain(line)))

            blocks = Block.Code(Language.Plain, shown) :: blocks
            plain = Nil

        lines match
          case List(line) => blocks = message(line) :: blocks

          case _ =>
            lines.each: (line: Text) =>
              val clause: Optional[Text] = Repl.messages.importedClause(line)

              if clause.absent then plain = line :: plain else clause.let: (clause: Text) =>
                flushPlain()
                blocks = imported(clause) :: blocks

            flushPlain()

    spans.each: (span: Repl.OutputSpan) =>
      if span.start > at then gap(plain.segment(at.z till span.start.z))
      val segment = plain.segment(span.start.z till (span.start + span.length).z)
      blocks = Block.Output(segment, error = span.stream == Repl.stderrStream) :: blocks
      at = span.start + span.length

    if at < plain.length then gap(plain.skip(at))
    blocks.reverse

  // The result line, `name = value : Type <: base`, as code around the value's exhibit: one
  // paragraph when the value is phrasing, a group around it when it is flow.
  def result(name: Optional[Text], value: Optional[Inline | Block], tpe: Optional[Repl.TypeText])
  :   List[Block] =

    if value.absent && tpe.absent then Nil else
      val binding: List[Inline] = name.lay(Nil: List[Inline]): (name: Text) =>
        val tokens: List[Token] =
          List
            ( Token(name, Token.Accent.Term, Token.Role.Binding),
              Token(t" ", Token.Accent.Unparsed),
              Token(t"=", Token.Accent.Parens),
              Token(t" ", Token.Accent.Unparsed) )

        List(Inline.Snippet(Language.Scala, tokens))

      val typed: List[Inline] = tpe.lay(Nil: List[Inline]): (tpe: Repl.TypeText) =>
        // The names in the type, where the engine rendered it and so knows them.
        val names: Map[Text, Text] = tpe match
          case named: Repl.NamedTypeText => named.names
          case _                         => Map()

        val widened: List[Token] = tpe.base.lay(Nil: List[Token]): (base: Text) =>
          Token(t" <: ", Token.Accent.Symbol) :: named(base, names)

        val tokens: List[Token] =
          Token(t": ", Token.Accent.Symbol) :: named(tpe.text, names) + widened

        List(Inline.Snippet(Language.Scala, tokens))

      value match
        // A command's block (a bytecode listing, a TASTy tree) has no binding and no type: it is
        // the whole reply, not a result line around it.
        case block: Block if binding.nil && typed.nil =>
          List(block)

        case block: Block =>
          val before: List[Block] = if binding.nil then Nil else List(Block.Paragraph(binding))
          val after: List[Block] = if typed.nil then Nil else List(Block.Paragraph(typed))
          List(Block.Group(before + List(block) + after))

        case inline: Inline =>
          List(Block.Paragraph(binding + List(inline) + typed))

        case _ =>
          List(Block.Paragraph(binding + typed))

  // A stack trace, trimmed to the user's frames, through the model's own exhibition.
  def trace(trace: StackTrace): Block = trace.exhibit

  // A reply's blocks, told apart, for whoever shows the parts of a reply separately (the REST
  // API, whose answer has a field for each): what the line printed, with what the engine said
  // of it; what is wrong, which is the compiler's diagnostics, a stack trace or the notice of
  // an interruption; and the value of the result line, without the binding and the type which
  // stand about it there, since a reply says those itself.
  case class Parts
    ( output: List[Block], problems: List[Block], value: Optional[Inline | Block] )

  private def diagnostic(block: Block): Boolean = block match
    case Block.Diagnostic(_, _, _, _, _, _) => true
    case _                                  => false

  // The value within the blocks `result` made, given whether it was named and typed: one
  // inline of a paragraph or one block of a group, between the binding and the type, or the
  // block which is the whole result where there is neither.
  private def valued(result: List[Block], named: Boolean, typed: Boolean)
  :   Optional[Inline | Block] =

    val before: Int = if named then 1 else 0
    val after: Int = if typed then 1 else 0

    result.head.let:
      case block if !named && !typed => block
      case Block.Paragraph(content)  => content.skip(before).skip(after, Rtl).head
      case Block.Group(content)      => content.skip(before).skip(after, Rtl).head
      case block                     => block

  // The blocks of a reply which shows something: none, of any other.
  def of(reply: Repl.Reply): List[Block] = reply match
    case Repl.Reply.Ran(_, _, _, _, _, _, _, _, blocks) => decode(blocks)
    case Repl.Reply.Threw(_, _, _, _, _, blocks)        => decode(blocks)
    case Repl.Reply.Rejected(_, _, _, blocks)           => decode(blocks)
    case Repl.Reply.Crashed(_, _, _, blocks)            => decode(blocks)
    case Repl.Reply.Advised(_, _, _, blocks)            => decode(blocks)
    case _                                              => Nil

  // A reply's blocks are its output, then its diagnostics, then its result (`Repl#react`), and
  // the output is as many blocks as `output` makes of the reply's own text and spans.
  def parts(reply: Repl.Reply): Parts =
    val all: List[Block] = of(reply)

    reply match
      case Repl.Reply.Ran(_, _, plain, tpe, name, _, _, spans, _) =>
        val printed: Int = output(plain, spans, false).size
        val rest: List[Block] = all.skip(printed)
        val problems: List[Block] = rest.keep(diagnostic)
        val result: List[Block] = rest.skip(problems.size)
        Parts(all.keep(printed), problems, valued(result, name.present, tpe.present))

      case Repl.Reply.Threw(_, plain, _, _, spans, _) =>
        val printed: Int = output(plain, spans, false).size
        Parts(all.keep(printed), all.skip(printed), Unset)

      case _ =>
        Parts(Nil, all, Unset)

  // Blocks on the wire: a TEL document of a group, empty for none (see `Repl.Reply`).
  // The wire form of a run of blocks: a product at the document's root, since a TEL document is
  // a record and a bare sum would lose its variant tag.
  object Payload:
    import contingency.strategies.throwUnsafely
    given telEncodable: Payload is Tel.Encodable = Tel.EncodableDerivation.derived[Payload]

    given telDecodable: Payload is Tel.Decodable =
      scala.caps.unsafe.unsafeAssumePure(Tel.DecodableDerivation.derived[Payload])

  case class Payload(content: List[Block])

  // No empty text may reach the document: stratiform writes an empty atom with the spacing
  // before it, which its own parser refuses as a trailing space (fixed upstream, pending a
  // release), so an empty line is a line of no tokens and an empty message is left out.
  def encode(blocks: List[Block]): Text = if blocks.nil then t"" else Payload(blocks).in[Tel].show

  def decode(text: Text): List[Block] =
    if text == t"" then Nil else safely(text.read[Tel].as[Payload]).lay(Nil: List[Block])(_.content)
