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

import anthology.Compiler.Notice
import anticipation.*
import delicious.*  // Markup, Reifier
import escapade.*
import gossamer.*
import pyrocosm.{Block, Notices}
import rudiments.*
import stenography.*
import stenography.Syntax.Imports
import vacuous.*

// Renders compiler notices for a REPL reply as Pyrocosm's diagnostics, re-rendering the TYPES
// embedded in each error message through stenography. Under `-Zsemantic-diagnostics` the
// compiler wraps every interpolated type of a message in in-band markers carrying its pickled
// TASTy, and interpolated trees as `code` nodes; `delicious` parses that into a `Markup` tree
// and its `Reifier` turns each type marker's TASTy back into a `stenography.Syntax`. Anything
// which cannot be reified falls back to the compiler's own printed text, and a notice with no
// semantic markup at all to its plain message. How a diagnostic looks is each front-end's
// affair, and Pyrocosm's renderers': there is no text rendering of Flame's own.
object SemanticRender:
  // The stenography rendering of a type marker (Unset reifier, or a failed reification, falls back
  // to the compiler-printed text the marker also carries in `plain`).
  private def typeText(typed: Markup.Typed, reifier: Optional[Reifier])(using Imports): Text =
    reifier.lay(Unset: Optional[Syntax])(_.syntax(typed)).let(_.text).or(typed.plain)

  // The notices as Pyrocosm blocks: one diagnostic per `Notice`, through Pyrocosm's own
  // conversion of the compiler's markup (types as types, code samples as code, a multi-line
  // sample as a code block, the lines of a missing-given search toned), each type marker
  // rendered by stenography when a reifier is given. A REPL's notice names a virtual file,
  // which is not shown; the submission it concerns is already in the transcript, marked.
  def blocks(notices: List[Notice], reifier: Optional[Reifier])(using Imports): List[Block] =
    notices.map: (notice: Notice) =>
      Notices.diagnostic
        ( notice.copy(file = t""),
          types = { (typed: Markup.Typed) => typeText(typed, reifier) } )

  def stripAnsi(text: Text): Text = text.unstyled
