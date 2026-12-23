                                                                                                  /*
┏━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━┓
┃                                                                                                  ┃
┃                                 ╭───╮╭───╮                                                       ┃
┃                                 │   ││   │                                                       ┃
┃                                 │   │╰───╯                                                       ┃
┃                                 │   │╭───╮╭───╮╌────╮╭─────────╮                                 ┃
┃                                 │   ││   ││   ╭──╮  ││   ╭─╮   │                                 ┃
┃                                 │   ││   ││   │  ╰──╯│   │ │   │                                 ┃
┃                                 │   ││   ││   │      │   │ │   │                                 ┃
┃                                 │   ││   ││   │      │   ╰─╯   │                                 ┃
┃                                 ╰───╯╰───╯╰───╯      ╰─────╌╰──╯                                 ┃
┃                                                                                                  ┃
┃    LIRA, version 0.1.0.                                                                          ┃
┃    © Copyright 2026 Jon Pretty, Propensive OÜ.                                                   ┃
┃                                                                                                  ┃
┃    The primary distribution site is:                                                             ┃
┃                                                                                                  ┃
┃        https://lira.nexus/                                                                       ┃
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
package fury

import soundness.*

// A universe is the form what is compiled has (`jvm`, `sjsir`, `nir`), and may be for one
// platform: `nir/linux` is NIR for Linux, and `nir/linux/arm64` NIR for Linux on that
// processor. The platform is named as an executable's type names it (`exe/linux/arm64`), so
// that an operating system is said one way wherever it is said, and a compiler whose output
// is for one platform from the start has a universe which is never without one.
//
// A universe with more of a platform is more specific than one with less of the same, and
// what is written for the less specific is so for the more specific too.
object Universes:
  // The form alone, which decides the compiler's backend and what can host the code.
  def base(universe: Text): Text = universe.cut(t"/").head

  def platform(universe: Text): Optional[Text] =
    if universe.contains(t"/") then universe.skip(base(universe).length + 1) else Unset

  // Whether what is written for `name` is so for `universe`: it is that universe, or one
  // which is less specific.
  def covers(name: Text, universe: Text): Boolean =
    name == universe || universe.starts(t"$name/")

  // The universe and each which covers it, the least specific first.
  def lineage(universe: Text): List[Text] = List.build: lineage =>
    var name: Text = t""

    universe.cut(t"/").each: part =>
      name = if name == t"" then part else t"$name/$part"
      lineage.add(name)

  // The universe which is `universe` to those who say what differs only for the universes
  // `named`: the most specific of them which covers it, or else its form alone. What is built
  // for one is what would be built for the other, so it is built once, for this one.
  //
  // What is built for a platform's own universe is of that platform alone, and is never
  // another's: it is built for each.
  def settled(universe: Text, named: Set[Text]): Text =
    if base(universe) == Rust.universe then universe
    else lineage(universe).reverse.seek(named.has(_)).or(base(universe))

  // Whether the registry has the universe: its form, and a platform which is one the registry
  // has, or the beginning of one.
  def known(universe: Text): Boolean =
    Builtins.universes.has(base(universe)) && platform(universe).lay(true): platform =>
      Builtins.platforms.keys.to[List].exists(covers(platform, _))
