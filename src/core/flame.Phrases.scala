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

import soundness.*

// Flame's own words, in each language its interface is written in: what it says around a
// session's code and results, as distinct from the code, the compiler's messages and the
// engine's own (an import's confirmation, a command's help), which are rendered once for a
// session any reader may join, and are not translated. Each is read under the reader's `Locale`, as
// `Phrases.sessions()`. A terminal is read in English; a page, in its reader's language.
//
// No `Locale` is in scope here, and none should be: `|` on a `Polyglot` picks one language at
// once where it finds one.
object Phrases:
  import pyrocosm.Tongue.{it, pt, ru, zh, ja}

  // The languages Flame's interface is written in: those Pyrocosm's is, which are the languages
  // Soundness's documentation is translated into.
  type Spoken = en & fr & de & es & it & pt & pl & ru & zh & ja & tr & id & ko
  type Phrase = Polyglot[Text, Spoken]

  // Turkish, Indonesian and Korean, as `pyrocosm.Tongue` has Italian and the rest, until the
  // Pyrocosm this is built against has them too.
  object tr extends cosmopolite.Language(t"tr") { type Code = tr }
  trait tr

  object id extends cosmopolite.Language(t"id") { type Code = id }
  trait id

  object ko extends cosmopolite.Language(t"ko") { type Code = ko }
  trait ko

  private val tongues: List[cosmopolite.Language { type Code >: Spoken }] =
    List(en, fr, de, es, it, pt, pl, ru, zh, ja, tr, id, ko)

  val spoken: List[Text] = tongues.map(_.code)

  val english: Locale[Spoken] = Locale(en)

  // The locale Flame's words are read in, for a language a reader would have: its own, where
  // Flame has words for it, as `fr` for `fr-CA`; English otherwise.
  def locale(tongue: Optional[Text]): Locale[Spoken] =
    val code: Text = tongue.let(_.cut(t"-").head).let(_.lower).or(t"en")
    Locale(tongues.seek(_.code == code).or(en))

  // The locale for a reader who would have these languages, the most wanted first.
  def locale(audience: pyrocosm.Audience): Locale[Spoken] =
    locale(pyrocosm.Tongue.choose(audience.languages, spoken))

  // The panel of sessions beside the transcript.
  val sessions: Phrase =
    en(t"Sessions") | fr(t"Sessions") | de(t"Sitzungen") | es(t"Sesiones") | it(t"Sessioni") |
      pt(t"Sessões") | pl(t"Sesje") | ru(t"Сеансы") | zh(t"会话") | ja(t"セッション") | tr(t"Oturumlar") |
      id(t"Sesi") | ko(t"세션")

  // What a line is doing while its result is awaited, and what the server is.
  val evaluating: Phrase =
    en(t"evaluating") | fr(t"évaluation") | de(t"werte aus") | es(t"evaluando") |
      it(t"valutazione") | pt(t"avaliando") | pl(t"obliczanie") | ru(t"вычисление") | zh(t"正在求值") |
      ja(t"評価中") | tr(t"değerlendiriliyor") | id(t"mengevaluasi") | ko(t"평가 중")

  val diagnosing: Phrase =
    en(t"diagnosing") | fr(t"diagnostic") | de(t"diagnostiziere") | es(t"diagnosticando") |
      it(t"diagnosi") | pt(t"diagnosticando") | pl(t"diagnozowanie") | ru(t"диагностика") |
      zh(t"正在诊断") | ja(t"診断中") | tr(t"tanılanıyor") | id(t"mendiagnosis") | ko(t"진단 중")

  val seekingAdvice: Phrase =
    en(t"seeking advice") | fr(t"recherche de conseils") | de(t"hole Rat ein") |
      es(t"buscando consejo") | it(t"richiesta di consigli") | pt(t"buscando conselhos") |
      pl(t"szukanie porady") | ru(t"поиск совета") | zh(t"正在寻求建议") | ja(t"助言を取得中") |
      tr(t"öneri aranıyor") | id(t"mencari saran") | ko(t"조언을 구하는 중")

  val warmingUp: Phrase =
    en(t"warming up") | fr(t"préchauffage") | de(t"wärme auf") | es(t"calentando") |
      it(t"riscaldamento") | pt(t"aquecendo") | pl(t"rozgrzewanie") | ru(t"прогрев") | zh(t"正在预热") |
      ja(t"ウォームアップ中") | tr(t"ısınıyor") | id(t"pemanasan") | ko(t"준비 중")

  // The server did not answer in time.
  val noResponse: Phrase =
    en(t"No response from the server") | fr(t"Pas de réponse du serveur") |
      de(t"Keine Antwort vom Server") | es(t"Sin respuesta del servidor") |
      it(t"Nessuna risposta dal server") | pt(t"Sem resposta do servidor") |
      pl(t"Brak odpowiedzi serwera") | ru(t"Сервер не отвечает") | zh(t"服务器没有响应") |
      ja(t"サーバーから応答がありません") | tr(t"Sunucudan yanıt yok") | id(t"Tidak ada respons dari server") |
      ko(t"서버에서 응답이 없습니다")

  // Beneath a line which reads as natural language while it is typed, and once it is entered.
  val proseHint: Phrase =
    en(t"reads as natural language; a space before it makes it Scala") |
      fr(t"se lit comme du langage naturel ; une espace devant en fait du Scala") |
      de(t"liest sich wie natürliche Sprache; ein Leerzeichen davor macht es zu Scala") |
      es(t"se lee como lenguaje natural; un espacio delante lo convierte en Scala") |
      it(t"si legge come linguaggio naturale; uno spazio davanti lo rende Scala") |
      pt(t"lê-se como linguagem natural; um espaço antes o torna Scala") |
      pl(t"wygląda na język naturalny; spacja na początku zrobi z tego kod Scali") |
      ru(t"читается как естественный язык; пробел в начале сделает это кодом Scala") |
      zh(t"看起来像自然语言；在前面加一个空格即可作为 Scala 代码") | ja(t"自然言語として読み取られます。先頭に空白を入れると Scala になります") |
      tr(t"doğal dil olarak okunuyor; başına bir boşluk koymak onu Scala yapar") |
      id(t"terbaca sebagai bahasa alami; spasi di depannya menjadikannya Scala") |
      ko(t"자연어로 읽힙니다. 앞에 공백을 넣으면 Scala가 됩니다")

  val proseUnanswered: Phrase =
    en
      ( t"This reads as natural language, which flame cannot answer yet. To evaluate it as " +
        t"Scala, insert a space before it." ) |
      fr
        ( t"Ceci se lit comme du langage naturel, auquel flame ne sait pas encore répondre. " +
          t"Pour l'évaluer comme du Scala, insérez une espace devant." ) |
      de
        ( t"Das liest sich wie natürliche Sprache, die flame noch nicht beantworten kann. Um " +
          t"es als Scala auszuwerten, fügen Sie ein Leerzeichen davor ein." ) |
      es
        ( t"Esto se lee como lenguaje natural, que flame aún no puede responder. Para " +
          t"evaluarlo como Scala, inserte un espacio delante." ) |
      it
        ( t"Questo si legge come linguaggio naturale, a cui flame non sa ancora rispondere. " +
          t"Per valutarlo come Scala, inserisci uno spazio davanti." ) |
      pt
        ( t"Isto se lê como linguagem natural, que o flame ainda não consegue responder. Para " +
          t"avaliá-lo como Scala, insira um espaço antes." ) |
      pl
        ( t"To wygląda na język naturalny, na który flame nie potrafi jeszcze odpowiedzieć. " +
          t"Aby obliczyć to jako kod Scali, wstaw spację na początku." ) |
      ru
        ( t"Это читается как естественный язык, на который flame пока не умеет отвечать. " +
          t"Чтобы вычислить это как код Scala, вставьте пробел в начале." ) |
      zh(t"这看起来像自然语言，flame 目前还无法回答。若要作为 Scala 求值，请在前面加一个空格。") |
      ja(t"これは自然言語として読み取られますが、flame はまだ答えられません。Scala として評価するには、先頭に空白を入れてください。") |
      tr
        ( t"Bu, doğal dil olarak okunuyor; flame buna henüz yanıt veremiyor. Scala olarak " +
          t"değerlendirmek için başına bir boşluk ekleyin." ) |
      id
        ( t"Ini terbaca sebagai bahasa alami, yang belum dapat dijawab flame. Untuk " +
          t"mengevaluasinya sebagai Scala, sisipkan spasi di depannya." ) |
      ko(t"자연어로 읽히는데, flame은 아직 이에 답할 수 없습니다. Scala로 평가하려면 앞에 공백을 넣으세요.")

  // `/quit` on a page, which may not stop the server.
  val cannotStop: Phrase =
    en(t"A page cannot stop the server; close the tab to leave the session") |
      fr(t"Une page ne peut pas arrêter le serveur ; fermez l'onglet pour quitter la session") |
      de
        ( t"Eine Seite kann den Server nicht beenden; schließen Sie den Tab, um die Sitzung " +
          t"zu verlassen" ) |
      es(t"Una página no puede detener el servidor; cierre la pestaña para salir de la sesión") |
      it(t"Una pagina non può arrestare il server; chiudi la scheda per lasciare la sessione") |
      pt(t"Uma página não pode parar o servidor; feche a aba para sair da sessão") |
      pl(t"Strona nie może zatrzymać serwera; zamknij kartę, aby opuścić sesję") |
      ru(t"Страница не может остановить сервер; закройте вкладку, чтобы выйти из сеанса") |
      zh(t"页面无法停止服务器；关闭标签页即可离开会话") | ja(t"ページからサーバーを停止することはできません。セッションを終了するにはタブを閉じてください") |
      tr(t"Bir sayfa sunucuyu durduramaz; oturumdan ayrılmak için sekmeyi kapatın") |
      id(t"Halaman tidak dapat menghentikan server; tutup tab untuk meninggalkan sesi") |
      ko(t"페이지에서는 서버를 중지할 수 없습니다. 세션을 떠나려면 탭을 닫으세요")
