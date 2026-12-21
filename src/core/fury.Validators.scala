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

// The validators the shipped schemas' scalars name (build.schema.tel and its siblings): each is
// a shape check on one atom, never a resolution — whether a module reference resolves is `fury
// resolve`'s business, and whether a form is registered is the registry's (fury.md §7).
//
// A rejection is ↯/f.33.13, and each validator's is its variant, numbered as they are listed in
// the registry. `Diagnostic.Scalar` has no field for a code, so a rejection's message begins
// with its code's label, from which `Check` takes it into the diagnostic's code.
object Validators:
  import Tel.Validator.{Diagnostic, Registry, Request, Response}

  val registry: Registry = Registry.withFallback:
    new Registry:
      override def apply(request: Request): Response = request match
        case Request.Scalar(method, value) => method.s match
          case "module-ref"    => moduleRef(value)
          case "selector"      => selector(value)
          case "realm"         => realm(value)
          case "glob"          => nonEmpty(value, 3, t"a glob")
          case "form"          => form(value, 4, t"a form")
          case "path"          => nonEmpty(value, 5, t"a path")
          case "digest"        => digest(value)
          case "address"       => address(value)
          case "kind"          => kebab(value, 7, t"a presumption kind")
          case "toolchain-ref" => toolchainRef(value)
          case "app-type"      => form(value, 9, t"an application type")
          case "entry"         => nonEmpty(value, 10, t"an entry")
          case "discipline-id" => disciplineId(value)
          case "effect"        => effect(value)
          case "parameter"     => parameter(value)
          case _               => unknown(method)

        case Request.Struct(method, _) => unknown(method)

  // Not a rejection, and so without a code: `Registry.withFallback` recognizes this message, and
  // asks stratiform's built-in validators instead.
  private def unknown(method: Text): Response =
    Response.Invalid(Diagnostic.Scalar(t"unknown validator '$method'"))

  private def fail(value: Text, variant: Int, message: Text): Response =
    val label: Text = FuryBolts(FuryBolts.core, 13, variant).label
    Response.Invalid(Diagnostic.Scalar(t"$label $message", (0, value.s.length)))

  private def matches(value: Text, pattern: String): Boolean = value.s.matches(pattern)

  // One kebab-case segment: lowercase letters and digits, single hyphens within.
  private val segment: String = "[a-z0-9]+(-[a-z0-9]+)*"

  // A dotted name: kebab segments joined by `.` — a DNS domain (`soundness.dev`) or a vendor-named
  // contract (`java.base`, hosts.md §3).
  private val dotted: String = segment + "(\\." + segment + ")*"

  // A DNS-style domain: two or more dotted segments.
  private val domain: String = segment + "(\\." + segment + ")+"

  private def kebab(value: Text, variant: Int, what: Text): Response =
    if matches(value, segment) then Response.Valid
    else
      val rule: Text = t"lowercase letters, digits and single hyphens"
      fail(value, variant, t"$what must be kebab-case: $rule")

  private def nonEmpty(value: Text, variant: Int, what: Text): Response =
    if value.s.isEmpty then fail(value, variant, t"$what must not be empty") else Response.Valid

  // A module name (kebab, or vendor-dotted for a host contract), a project-qualified
  // `<project>/<module>`, or an index coordinate `<domain>/<name>`.
  private def moduleRef(value: Text): Response =
    if matches(value, dotted) || matches(value, dotted + "/" + segment) ||
        matches(value, "https://[^/\\s]+/\\S+")
    then Response.Valid
    else
      val rule: Text = t"a name, <project>/<module>, <domain>/<name> or an https address"
      fail(value, 1, t"a module reference is $rule")

  // A universe, and then as much of a platform as it is for: `nir`, `nir/linux/arm64/musl`.
  private def realm(value: Text): Response =
    if matches(value, segment + "(/" + segment + "){0,3}") then Response.Valid
    else fail(value, 15, t"a universe is a name, and then the platform it is for: nir/linux/arm64")

  // The SHA-256 hash of a file, as `shasum -a 256` prints it.
  private def digest(value: Text): Response =
    if matches(value, "[0-9a-f]{64}") then Response.Valid
    else fail(value, 14, t"a hash is the SHA-256 of a file, as 64 hexadecimal digits")

  // A version prefix `x[.y[.z]]`, or a tag name where the token is not version-shaped (§12.6): a
  // letter, then letters, digits, `-` and `.`.
  private def selector(value: Text): Response =
    if matches(value, "[0-9]+(\\.[0-9]+){0,2}") || matches(value, "[a-zA-Z][a-zA-Z0-9.-]*")
    then Response.Valid
    else fail(value, 2, t"a selector is a version prefix x[.y[.z]] or a tag name")

  // A form name, possibly `<family>/<parameter>` with a bound value (`exe/linux/amd64`), which
  // may itself have parts, or an angle-bracket placeholder (`oci-image/<platform>`).
  private def form(value: Text, variant: Int, what: Text): Response =
    if matches(value, segment + "((/" + segment + "){1,3}|/<[a-z]+>)?") then Response.Valid
    else fail(value, variant, t"$what is a kebab-case form, optionally with a /<parameter>")

  private def address(value: Text): Response =
    if matches(value, domain + "(/[a-zA-Z0-9._-]+)*") then Response.Valid
    else fail(value, 6, t"an address is a DNS name with an optional /-separated path prefix")

  // A discipline identifier, `<name>/<version>` (spec §11.1): `tasty/1`, `classfile/1`.
  private def disciplineId(value: Text): Response =
    if matches(value, segment + "/[0-9]+") then Response.Valid
    else fail(value, 11, t"a discipline identifier is <name>/<version>, e.g. tasty/1")

  // A setting's effect classification (tool.schema.tel): `output` or `nothing`.
  private def effect(value: Text): Response =
    if value == t"output" || value == t"nothing" then Response.Valid
    else fail(value, 12, t"a setting affects `output` or `nothing`")

  // A command's argument, as it is written on the command line: `--`, then a kebab-case name.
  private def parameter(value: Text): Response =
    if matches(value, "--" + segment) then Response.Valid
    else fail(value, 13, t"an argument is named as it is given, --<name>, in kebab-case")

  private def toolchainRef(value: Text): Response =
    if matches(value, segment) then Response.Valid
    else fail(value, 8, t"a toolchain is referred to by its name, which is in kebab-case")
