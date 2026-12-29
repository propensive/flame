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

import anticipation.Chroma
import pyrocosm.{CodeTheme, TerminalTheme, Token, Tone}

// Flame's terminal theme, in Pyrocosm's palette: code, and the roles Flame has always set in
// code's colours (a reference as a term, a figure as a number, success as a type), in those of
// `CodeTheme.Ember`, which are the Zed colours the REPL has always used and the ones a page
// sets the same code in; and every other role in those of Pyrocosm's own terminal theme. What
// is Flame's is the ground: the REPL is drawn inline, in the terminal's scrollback, and paints
// no ground of its own beneath its code.
object FlameTheme extends TerminalTheme:
  private val ember: TerminalTheme = TerminalTheme.Ember

  private def code(accent: Token.Accent): Chroma =
    TerminalTheme.chroma(CodeTheme.Ember.accent(accent))

  // The black of the terminal the colours were chosen for, which a subdued colour fades toward.
  def background: Chroma = Chroma(0x000000)
  def foreground: Chroma = TerminalTheme.chroma(CodeTheme.Ember.foreground)
  def muted: Chroma = ember.muted
  def key: Chroma = ember.key
  def reference: Chroma = code(Token.Accent.Term)
  def figure: Chroma = code(Token.Accent.Number)
  def units: Chroma = ember.units
  def link: Chroma = code(Token.Accent.String)
  def selection: Chroma = ember.selection

  def tone(tone: Tone): Chroma = tone match
    case Tone.Success => code(Token.Accent.Typal)
    case Tone.Failure => code(Token.Accent.Error)
    case Tone.Warning => ember.tone(Tone.Warning)
    case Tone.Muted   => ember.tone(Tone.Muted)
    case Tone.Accent  => code(Token.Accent.Term)
    case Tone.Info    => code(Token.Accent.String)

  def accent(accent: Token.Accent): Chroma = code(accent)
