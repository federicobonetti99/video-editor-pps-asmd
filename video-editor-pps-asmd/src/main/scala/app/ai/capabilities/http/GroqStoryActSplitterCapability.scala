package app.ai.capabilities.http

import app.ai.capabilities.StoryActSplitterCapability
import app.ai.domain.{AIDirectorError, ActBreakdown, StoryAct}

import java.net.URI
import java.net.http.{HttpRequest, HttpResponse}
import java.nio.charset.StandardCharsets
import java.time.Duration
import scala.util.Try
import scala.util.boundary.{Label, break}

final class GroqStoryActSplitterCapability(
                                            groqKeyOpt: Option[String] = sys.env.get("GROQ_API_KEY").map(_.trim).filter(_.nonEmpty),
                                            preferredModelOpt: Option[String] = None
                                          ) extends StoryActSplitterCapability:

  @volatile private var cachedModelOpt: Option[String] = preferredModelOpt

  override def splitIntoActs(story: String, targetActs: Int)(using Label[AIDirectorError]): ActBreakdown =
    val cleanStory = story.trim
    if cleanStory.isEmpty then
      break(AIDirectorError("La descrizione della storia non può essere vuota."))

    val groqKey = groqKeyOpt.getOrElse(
      break(AIDirectorError("Variabile d'ambiente GROQ_API_KEY mancante."))
    )

    val clampedActs = Math.max(2, Math.min(4, targetActs))
    val modelId = cachedModelOpt.getOrElse {
      val resolved = resolveBestGroqModel(groqKey)
      cachedModelOpt = Some(resolved)
      resolved
    }

    val systemInstruction =
      s"Sei uno showrunner cinematografico esperto. " +
        s"Analizza l'intera storia e dividila esattamente in $clampedActs atti narrativi cronologici e autoconsistenti " +
        s"(es. Atto 1: Inizio/Contesto, Atto 2: Sviluppo/Conflitto, Atto 3: Climax/Risoluzione). " +
        s"Invoca il tool dispatch_story_acts una sola volta. " +
        s"REGOLA VISIVA FONDAMENTALE: global_style_bible deve definire lo stile artistico unico, la palette colori, " +
        s"l'illuminazione e l'aspetto fisso del protagonista da mantenere coerenti in TUTTI gli atti. " +
        s"Ogni act summary deve raccontare in italiano in modo completo tutti gli eventi di quell'atto senza troncare frasi."

    val payload =
      s"""{
         |  "model": "${escapeJson(modelId)}",
         |  "temperature": 0.3,
         |  "tool_choice": "required",
         |  "messages": [
         |    {"role": "system", "content": "${escapeJson(systemInstruction)}"},
         |    {"role": "user", "content": "${escapeJson(cleanStory)}"}
         |  ],
         |  "tools": [
         |    {
         |      "type": "function",
         |      "function": {
         |        "name": "dispatch_story_acts",
         |        "description": "Suddivide una storia lunga in atti narrativi coerenti con una Bibbia di stile globale condivisa.",
         |        "parameters": {
         |          "type": "object",
         |          "properties": {
         |            "global_style_bible": {
         |              "type": "string",
         |              "description": "Stile artistico globale, illuminazione e aspetto base del protagonista condivisi tra tutti i registi d'atto."
         |            },
         |            "acts": {
         |              "type": "array",
         |              "description": "Elenco ordinato degli atti narrativi.",
         |              "items": {
         |                "type": "object",
         |                "properties": {
         |                  "act_number": { "type": "integer", "description": "Numero progressivo dell'atto da 1 a N." },
         |                  "title": { "type": "string", "description": "Titolo sintetico dell'atto." },
         |                  "summary": { "type": "string", "description": "Trama dettagliata e completa di questo singolo atto in italiano." }
         |                },
         |                "required": ["act_number", "title", "summary"]
         |              }
         |            }
         |          },
         |          "required": ["global_style_bible", "acts"]
         |        }
         |      }
         |    }
         |  ]
         |}""".stripMargin

    val responseBody = Try {
      val request = HttpRequest.newBuilder()
        .uri(URI.create("https://api.groq.com/openai/v1/chat/completions"))
        .timeout(Duration.ofSeconds(40))
        .header("Authorization", s"Bearer $groqKey")
        .header("Content-Type", "application/json")
        .POST(HttpRequest.BodyPublishers.ofString(payload, StandardCharsets.UTF_8))
        .build()

      val response = SharedHttpClient.send(request, HttpResponse.BodyHandlers.ofString(StandardCharsets.UTF_8))
      if response.statusCode() == 200 then response.body()
      else break(AIDirectorError(s"Errore Groq nello splitting atti (HTTP ${response.statusCode()}): ${response.body().take(250)}"))
    }.getOrElse(break(AIDirectorError("Errore di rete durante la suddivisione in atti su Groq.")))

    parseActsFromGroq(responseBody)

  private def resolveBestGroqModel(groqKey: String)(using Label[AIDirectorError]): String =
    val body = Try {
      val request = HttpRequest.newBuilder()
        .uri(URI.create("https://api.groq.com/openai/v1/models"))
        .timeout(Duration.ofSeconds(20))
        .header("Authorization", s"Bearer $groqKey")
        .GET()
        .build()

      val response = SharedHttpClient.send(request, HttpResponse.BodyHandlers.ofString(StandardCharsets.UTF_8))
      if response.statusCode() == 200 then response.body()
      else break(AIDirectorError(s"Impossibile leggere i modelli Groq (HTTP ${response.statusCode()})."))
    }.getOrElse(break(AIDirectorError("Errore di rete nel recupero dei modelli Groq.")))

    val root = MiniJson.parse(body).getOrElse(
      break(AIDirectorError("Risposta JSON non valida dall'endpoint modelli Groq."))
    )

    val ids = for
      obj    <- root.obj.toList
      data   <- obj.get("data").flatMap(_.arr).toList
      item   <- data
      fields <- item.obj.toList
      id     <- fields.get("id").flatMap(_.str).toList
      if GroqStoryboardPlannerCapability.scoreGroqModel(id) > 0
    yield id

    ids.distinct
      .sortBy(id => -GroqStoryboardPlannerCapability.scoreGroqModel(id))
      .headOption
      .getOrElse(break(AIDirectorError("Nessun modello chat disponibile sul tuo account Groq.")))

  private[ai] def parseActsFromGroq(responseBody: String)(using Label[AIDirectorError]): ActBreakdown =
    val root = MiniJson.parse(responseBody).getOrElse(
      break(AIDirectorError("Risposta JSON Groq non parsabile nello splitting atti."))
    )

    val toolCalls = for
      rootObj <- root.obj.toList
      choices <- rootObj.get("choices").flatMap(_.arr).toList
      first   <- choices.headOption.flatMap(_.obj).toList
      msg     <- first.get("message").flatMap(_.obj).toList
      calls   <- msg.get("tool_calls").flatMap(_.arr).toList
      call    <- calls
      callObj <- call.obj.toList
      fnObj   <- callObj.get("function").flatMap(_.obj).toList
      argsStr <- fnObj.get("arguments").flatMap(_.str).toList
    yield argsStr

    val argsJsonStr = toolCalls.headOption.getOrElse(
      break(AIDirectorError(s"Nessuna tool_call dispatch_story_acts trovata: ${responseBody.take(300)}"))
    )

    val argsObj = MiniJson.parse(argsJsonStr).toOption.flatMap(_.obj).getOrElse(
      break(AIDirectorError("Argomenti della tool_call dispatch_story_acts non validi."))
    )

    val globalStyle = argsObj.get("global_style_bible").flatMap(_.str).getOrElse("")
    val rawActs = argsObj.get("acts").flatMap(_.arr).getOrElse(Nil)

    val acts = rawActs.flatMap { item =>
      for
        aObj    <- item.obj
        num     <- aObj.get("act_number").flatMap(_.double).map(_.toInt)
        title   <- aObj.get("title").flatMap(_.str)
        summary <- aObj.get("summary").flatMap(_.str)
        if summary.trim.nonEmpty
      yield StoryAct(num, title, summary.trim)
    }.sortBy(_.actNumber)

    if acts.isEmpty then
      break(AIDirectorError("Lo showrunner non ha prodotto alcun atto narrativo valido."))

    ActBreakdown(globalStyle, acts)