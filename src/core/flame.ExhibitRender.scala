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
import contingency.strategies.throwUnsafely
import gossamer.*
import hieroglyph.codepages.utf8Codepage
import pyrocosm.{Block, Inline, Presentable}
import rudiments.*
import spectacular.*
import stratiform.*
import turbulence.*
import vacuous.*

// The rendering of a result value under `Repl.Rendering.Exhibit`, expanded INSIDE the compiled
// wrapper where the value's static type is known: Pyrocosm's `Presentable`, whose own cascade
// ends in `Showable`, a structural derivation and `Inspectable`, so it always resolves (the
// media instances are imported at the expansion site; see `Repl.renderInto`). The exhibit
// crosses `ReplBridge` as text, so `Outcome` and the bridge keep their `Text`: TEL, tagged with
// whether it is phrasing or flow.
object ExhibitRender:
  inline def render[value: Presentable as presentable](v: value): Text =
    encode(presentable.exhibit(v))

  def encode(form: Inline | Block): Text = form match
    case inline: Inline => t"inline:${inline.in[Tel].show}"
    case block: Block   => t"block:${block.in[Tel].show}"

  def decode(text: Text): Inline | Block =
    if text.starts(t"block:") then text.chomp(t"block:").read[Tel].as[Block]
    else if text.starts(t"inline:") then unquoted(text.chomp(t"inline:").read[Tel].as[Inline])
    else Inline.Textual(text)

  // Whether an encoded exhibit is that of the unit value, which a bare expression's result line
  // does not show.
  def unit(exhibit: Text): Boolean =
    exhibit.starts(t"inline:") && safely(decode(exhibit) == Inline.Textual(t"()")).or(false)

  // An inspection that found no instance marks the `toString` it fell back on with curly
  // quotes; the exhibit shows that `toString` plainly.
  private def unquoted(inline: Inline): Inline = inline match
    case Inline.Textual(text0) =>
      val text = text0.trim

      if text.length > 1 && text.starts(t"\u201c") && text.ends(t"\u201d")
      then Inline.Textual(text.chomp(t"\u201c").chomp(t"\u201d", Rtl))
      else Inline.Textual(text0)

    case Inline.Phrase(content)      => Inline.Phrase(content.map(unquoted))
    case Inline.Toned(tone, content) => Inline.Toned(tone, content.map(unquoted))
    case other                       => other
