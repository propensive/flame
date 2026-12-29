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
import gossamer.*
import hellenism.*
import mandible.*
import pyrocosm.{Block, Bytecodes, Inline, Language, Token}
import rudiments.*
import vacuous.*

// Renders the JVM bytecode of a compiled class for the REPL's `/bytecode` command. Uses Soundness
// `mandible`: `Classfile(resource)` reads the class BYTES through a `Classloader` (it does not
// load or initialise the class), and each `Method`'s disassembled `Bytecode` is shown as a table
// (Source | Offset | Opcode | Stack), Pyrocosm's `Block.Table`, which each front-end draws.
// Names are demangled by digression's rules, and the wrapper object by Flame's (`Names`).
object BytecodeRender:
  // Method names that are compiler scaffolding, never the user's code: the constructors and the
  // `writeReplace` the wrapper object gets for serialization. Filtered out so the listing shows
  // only the disassembled user methods.
  private val synthetic: Set[Text] = Set(t"<init>", t"<clinit>", t"writeReplace")

  // Every non-synthetic method of `resource` (a `<class>.class` resource name loadable by
  // `classloader`) as blocks: each a group of its demangled name, as a bound term, and its
  // bytecode's table. `Unset` if the class can't be read (absent, or not a class file the
  // parser accepts) or has no disassemblable user method; the caller reports either.
  def blocks(resource: Text)(using Classloader): Optional[Block] =
    safely:
      Classfile(resource).let: classfile =>
        val groups: List[Block] =
          classfile.methods
            .filter: method => !synthetic.has(method.name)
            .map: method => (method.name, method.bytecode)
            .sweep { case (name, code: Bytecode) => group(name, code) }

        if groups.nil then Unset else Names.block(Block.Group(groups))

  private def group(name: Text, code: Bytecode): Block =
    val header: Token = Token(Names.rewrite(name, true), Token.Accent.Term, Token.Role.Binding)
    val snippet: Inline = Inline.Snippet(Language.Scala, List(header))
    val title: Block = Block.Paragraph(List(Inline.Strong(List(snippet))))
    Block.Group(List(title, Bytecodes.table(code)))
