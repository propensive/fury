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

// Fury's own words on its dashboard, in each language Pyrocosm's interface is written in
// (`Tongue.Chrome`): what it says around a build — the list of builds, how each stands, the
// steps worth naming — as distinct from what the build is called and what its steps are,
// which are the build file's words, and from what Fury prints in a terminal, which is in
// English. Each is read under the reader's `Locale`, as `Phrases.builds()`. When a build
// started is said by Pyrocosm, in the same languages (`Timing.ago`).
//
// No `Locale` is in scope here, and none should be: `|` on a `Polyglot` picks one language at
// once where it finds one.
object Phrases:
  import pyrocosm.Tongue
  import Tongue.{en, fr, de, es, it, pt, pl, ru, zh, ja, tr, id, ko}

  // The panels, and what stands in a panel with nothing to show.
  val builds: Tongue.Phrase =
    en(t"Builds") | fr(t"Constructions") | de(t"Builds") | es(t"Compilaciones") |
      it(t"Compilazioni") | pt(t"Compilações") | pl(t"Kompilacje") | ru(t"Сборки") | zh(t"构建") |
      ja(t"ビルド") | tr(t"Derlemeler") | id(t"Build") | ko(t"빌드")

  val steps: Tongue.Phrase =
    en(t"Steps") | fr(t"Étapes") | de(t"Schritte") | es(t"Pasos") | it(t"Passaggi") |
      pt(t"Etapas") | pl(t"Kroki") | ru(t"Шаги") | zh(t"步骤") | ja(t"ステップ") | tr(t"Adımlar") |
      id(t"Langkah") | ko(t"단계")

  val noBuilds: Tongue.Phrase =
    en(t"No builds yet.") | fr(t"Aucune construction pour l'instant.") |
      de(t"Noch keine Builds.") | es(t"Aún no hay compilaciones.") |
      it(t"Ancora nessuna compilazione.") | pt(t"Ainda não há compilações.") |
      pl(t"Nie ma jeszcze kompilacji.") | ru(t"Сборок пока нет.") | zh(t"暂无构建。") |
      ja(t"ビルドはまだありません。") | tr(t"Henüz derleme yok.") | id(t"Belum ada build.") |
      ko(t"아직 빌드가 없습니다.")

  // What starts a build is a command, which is the same in every language.
  def startWith(command: Text): Tongue.Phrase =
    en(t"Start a build with `$command`.") | fr(t"Lancez une construction avec `$command`.") |
      de(t"Starten Sie einen Build mit `$command`.") |
      es(t"Inicie una compilación con `$command`.") |
      it(t"Avvia una compilazione con `$command`.") |
      pt(t"Inicie uma compilação com `$command`.") |
      pl(t"Uruchom kompilację poleceniem `$command`.") |
      ru(t"Запустите сборку командой `$command`.") | zh(t"使用 `$command` 开始构建。") |
      ja(t"`$command` でビルドを開始します。") | tr(t"`$command` ile bir derleme başlatın.") |
      id(t"Mulai build dengan `$command`.") | ko(t"`$command`(으)로 빌드를 시작하세요.")

  // How a build stands.
  val built: Tongue.Phrase =
    en(t"built") | fr(t"construit") | de(t"gebaut") | es(t"compilado") | it(t"compilato") |
      pt(t"compilado") | pl(t"zbudowano") | ru(t"собрано") | zh(t"已构建") | ja(t"ビルド済み") |
      tr(t"derlendi") | id(t"selesai") | ko(t"빌드됨")

  val failed: Tongue.Phrase =
    en(t"failed") | fr(t"échoué") | de(t"fehlgeschlagen") | es(t"fallido") | it(t"fallito") |
      pt(t"falhou") | pl(t"niepowodzenie") | ru(t"не удалось") | zh(t"失败") | ja(t"失敗") |
      tr(t"başarısız") | id(t"gagal") | ko(t"실패")

  val abandoned: Tongue.Phrase =
    en(t"abandoned") | fr(t"abandonné") | de(t"abgebrochen") | es(t"abandonado") |
      it(t"abbandonato") | pt(t"abandonado") | pl(t"porzucono") | ru(t"прервано") | zh(t"已放弃") |
      ja(t"中止") | tr(t"bırakıldı") | id(t"dibatalkan") | ko(t"중단됨")

  val paused: Tongue.Phrase =
    en(t"paused") | fr(t"en pause") | de(t"pausiert") | es(t"en pausa") | it(t"in pausa") |
      pt(t"em pausa") | pl(t"wstrzymano") | ru(t"приостановлено") | zh(t"已暂停") | ja(t"一時停止中") |
      tr(t"duraklatıldı") | id(t"dijeda") | ko(t"일시 중지됨")

  val building: Tongue.Phrase =
    en(t"building") | fr(t"en construction") | de(t"wird gebaut") | es(t"compilando") |
      it(t"in compilazione") | pt(t"compilando") | pl(t"w budowie") | ru(t"собирается") |
      zh(t"构建中") | ja(t"ビルド中") | tr(t"derleniyor") | id(t"sedang dibangun") | ko(t"빌드 중")

  // The steps which are worth naming, each kind under its heading.
  val compiling: Tongue.Phrase =
    en(t"Compiling") | fr(t"En compilation") | de(t"Wird kompiliert") | es(t"Compilando") |
      it(t"In compilazione") | pt(t"Compilando") | pl(t"Kompilowane") | ru(t"Компилируются") |
      zh(t"编译中") | ja(t"コンパイル中") | tr(t"Derleniyor") | id(t"Sedang dikompilasi") | ko(t"컴파일 중")

  val failures: Tongue.Phrase =
    en(t"Failed") | fr(t"Échouées") | de(t"Fehlgeschlagen") | es(t"Fallidos") | it(t"Falliti") |
      pt(t"Falharam") | pl(t"Niepowodzenia") | ru(t"Не удались") | zh(t"失败") | ja(t"失敗") |
      tr(t"Başarısız") | id(t"Gagal") | ko(t"실패")

  val notAttempted: Tongue.Phrase =
    en(t"Not attempted") | fr(t"Non tentées") | de(t"Nicht versucht") | es(t"No intentados") |
      it(t"Non tentati") | pt(t"Não tentadas") | pl(t"Nie podjęto") | ru(t"Не начаты") |
      zh(t"未尝试") | ja(t"未実行") | tr(t"Denenmedi") | id(t"Tidak dicoba") | ko(t"시도하지 않음")

  // How many steps a build has. A language whose word changes with the number in more ways
  // than one has the number after the word, which is then the same for every number.
  def stepCount(count: Int): Tongue.Phrase =
    val one: Boolean = count == 1

    en(if one then t"1 step" else t"$count steps") |
      fr(if one then t"1 étape" else t"$count étapes") |
      de(if one then t"1 Schritt" else t"$count Schritte") |
      es(if one then t"1 paso" else t"$count pasos") |
      it(if one then t"1 passaggio" else t"$count passaggi") |
      pt(if one then t"1 etapa" else t"$count etapas") | pl(t"kroki: $count") |
      ru(t"шаги: $count") | zh(t"$count 个步骤") | ja(t"$count ステップ") | tr(t"$count adım") |
      id(t"$count langkah") | ko(t"${count}단계")

  // How many of a build's steps have ended.
  def progress(ended: Int, count: Int): Tongue.Phrase =
    en(if count == 1 then t"$ended of 1 step" else t"$ended of $count steps") |
      fr(t"$ended sur $count étapes") | de(t"$ended von $count Schritten") |
      es(t"$ended de $count pasos") | it(t"$ended di $count passaggi") |
      pt(t"$ended de $count etapas") | pl(t"kroki: $ended z $count") |
      ru(t"шаги: $ended из $count") | zh(t"$count 个步骤中的 $ended 个") |
      ja(t"$count ステップ中 $ended") | tr(t"$count adımdan $ended") |
      id(t"$ended dari $count langkah") | ko(t"${count}단계 중 $ended")

  // What was done, and how long it took: `steps` and `time` are said already.
  def took(steps: Text, time: Text): Tongue.Phrase =
    en(t"$steps in $time") | fr(t"$steps en $time") | de(t"$steps in $time") |
      es(t"$steps en $time") | it(t"$steps in $time") | pt(t"$steps em $time") |
      pl(t"$steps w $time") | ru(t"$steps за $time") | zh(t"$steps，用时 $time") |
      ja(t"$steps（$time）") | tr(t"$time içinde $steps") | id(t"$steps dalam $time") |
      ko(t"$steps, $time")

  // What a chart of a build is, for a reader who cannot see it; `label` is the build's.
  def chart(label: Text): Tongue.Phrase =
    en(t"The steps of $label, and how far each has got") |
      fr(t"Les étapes de $label, et l'avancement de chacune") |
      de(t"Die Schritte von $label und wie weit jeder ist") |
      es(t"Los pasos de $label y el avance de cada uno") |
      it(t"I passaggi di $label e l'avanzamento di ciascuno") |
      pt(t"As etapas de $label e o progresso de cada uma") |
      pl(t"Kroki $label i postęp każdego z nich") | ru(t"Шаги $label и ход выполнения каждого") |
      zh(t"$label 的步骤及各自的进度") | ja(t"$label のステップとそれぞれの進捗") |
      tr(t"$label adımları ve her birinin ilerlemesi") |
      id(t"Langkah-langkah $label dan kemajuan masing-masing") | ko(t"$label 단계와 각 단계의 진행 상황")
