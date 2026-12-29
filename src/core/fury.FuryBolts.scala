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

// The bolt codes of Fury, which begin `↯/f`, as those of Pyrocosm and its other tools do
// (`pyrocosm.Bolts`). Each module of Fury is a subdivision, numbered after Pyrocosm's own and
// those of the tools before it; the record of what every code means is `bolt.tel` in
// propensive/pyrocosm.
object FuryBolts:
  // Errors 2 to 10 of `core` are retired: they were the lint's findings, released as such, and
  // are now those of `lint`, ↯/f.35.*. A code is never reused, so no new error takes them.
  //
  // Error 11 is retired too: it was a build file which validated and yet could not be decoded by
  // hand, which the derived decoder has no case of. Error 14 is a build file Fury cannot use,
  // other than for what TEL finds in it (`Buildfile.Error`).
  //
  // Error 19 is retired as well: it was a command of the build file given words it does not
  // take, which is a command line that was not understood, as any tool's is (↯/f.14.1).
  //
  // Errors 15 to 18 are of a build which cannot be planned (`Plan.Fault`, `Building`): the
  // module to build is not in the build file, a step needs one which is not, the steps need
  // each other in a circle, and no module was named. Errors 21 to 23 are of the universe a
  // build is for: a step is not for it, it is not one the registry has, and nothing builds
  // it yet.
  final val core     = 33
  final val launcher = 34

  // The findings of the lint, which once were errors of `core`.
  final val lint     = 35

  // The code of the `error`th error of `subdivision`, or of its `variant`th variant.
  def apply(subdivision: Int, error: Int, variant: Int = 0): fulminate.Bolt =
    pyrocosm.Bolts(subdivision, error, variant)
