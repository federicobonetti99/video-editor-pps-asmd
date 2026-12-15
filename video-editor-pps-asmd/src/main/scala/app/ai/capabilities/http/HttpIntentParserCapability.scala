package app.ai.capabilities.http

import app.ai.capabilities.IntentParserCapability
import app.ai.domain.{AIParseError, AdjustDirection, TrackType, UserIntent}

import java.net.URI
import java.net.http.{HttpRequest, HttpResponse}
import java.nio.charset.StandardCharsets
import java.time.Duration
import scala.util.Try
import scala.util.boundary.{Label, break}

final class HttpIntentParserCapability(
                                        groqKeyOpt: Option[String] = sys.env.get("GROQ_API_KEY").map(_.trim).filter(_.nonEmpty),
                                        preferredModelOpt: Option[String] = None
                                      ) extends IntentParserCapability:

  @volatile private var cachedModelId: Option[String] = preferredModelOpt

  override def parse(text: String)(using Label[AIParseError]): UserIntent =
    val cleaned = text.trim
    if cleaned.isEmpty then break(AIParseError("Il comando inserito è vuoto."))

    val groqKey = groqKeyOpt.getOrElse(
      break(AIParseError("Variabile d'ambiente GROQ_API_KEY mancante."))
    )

    val modelId = cachedModelId.getOrElse {
      val resolved = resolveBestToolModel(groqKey)
      cachedModelId = Some(resolved)
      resolved
    }

    val systemInstruction =
      "Sei l'interprete e router dei comandi della barra rapida di un video editor. " +
        "Analizza la richiesta dell'utente e invoca SEMPRE uno dei tool disponibili:\n" +
        "- generate_image: creare/generare un'immagine (traduci 'prompt' in inglese).\n" +
        "- generate_speech: generare una voce parlata / voiceover da un testo (estrai in 'text' la frase esatta da far pronunciare nella lingua richiesta).\n" +
        "- cut_clip: tagliare/dividere una clip. Se l'utente dice 'dove ho il cursore', 'al cursore', 'qui', 'a questo punto' o non indica un secondo preciso, imposta timestamp=-1.0 (e at_cursor=true). Se indica un secondo assoluto (es. 'a 3 secondi', 'al secondo 4.5'), imposta timestamp con quel valore numerico.\n" +
        "- apply_effect: applicare un nuovo effetto visivo ('ZoomIn', 'Pan', 'Shake', 'FadeIn', 'Brightness', 'Grayscale', 'Sepia', 'Invert', 'None'). Se l'effetto è 'Pan' e l'utente indica una direzione, imposta 'direction' ('LeftToRight', 'RightToLeft', 'BottomToTop', 'TopToBottom'). Quando specificato o riferito alla clip attiva/selezionata, l'operazione va applicata SOLO sulla clip selezionata (scope='selected_clip').\n" +
        "- adjust_effect: modificare i parametri di un effetto già attivo ('increase', 'decrease', 'set') SOLO sulla clip selezionata quando specificato/riferito alla clip corrente.\n" +
        "- adjust_audio_volume: modificare il volume audio ('increase', 'decrease', 'set', con 'value' lineare 0.0-2.0).\n" +
        "- add_track: aggiungere una nuova traccia 'video' o 'audio'.\n" +
        "- remove_clip: eliminare/rimuovere una clip (se riferita alla clip selezionata/corrente, imposta target='selected_clip').\n" +
        "- move_clip: spostare una clip; se la posizione è 'dove ho il cursore' / 'al cursore', usa target_time=-1.0 (at_cursor=true) e target='selected_clip'.\n" +
        "- snap_clips: allineare/agganciare le clip tra loro senza buchi (snap).\n" +
        "- remove_silences: rimuovere i silenzi o compattare le tracce.\n" +
        "- fill_clip_space: estendere/riempire gli spazi vuoti adiacenti (prima e/o dopo) attorno alla clip corrente/selezionata senza sovrapporsi ad altre clip.\n" +
        "- undo: annullare l'ultima azione.\n" +
        "- unknown: qualsiasi altra richiesta non supportata.\n" +
        "REGOLA FONDAMENTALE: quando l'utente menziona 'clip selezionata', 'questa clip', 'clip corrente' o specifica un intervento mirato su una clip, l'azione deve riguardare ESCLUSIVAMENTE la clip selezionata (scope/target = 'selected_clip'). Quando l'utente indica una posizione temporale tramite il cursore ('dove ho il cursore', 'al cursore', 'a cursore'), non inventare un tempo assoluto: usa sempre timestamp = -1.0."

    val toolsJson =
      """[
        |  {"type":"function","function":{"name":"generate_image","description":"Genera una nuova immagine.","parameters":{"type":"object","properties":{"prompt":{"type":"string"}},"required":["prompt"]}}},
        |  {"type":"function","function":{"name":"generate_speech","description":"Genera una voce parlata da un testo (Text-to-Speech).","parameters":{"type":"object","properties":{"text":{"type":"string","description":"La frase esatta che la voce deve pronunciare."}},"required":["text"]}}},
        |  {"type":"function","function":{"name":"cut_clip","description":"Taglia/divide la clip selezionata a un timestamp assoluto in secondi oppure dove si trova il cursore (timestamp = -1.0).","parameters":{"type":"object","properties":{"timestamp":{"type":"number","description":"Secondo assoluto (es. 2.5) oppure -1.0 se il taglio va fatto dove si trova il cursore ('dove ho il cursore', 'al cursore')."},"at_cursor":{"type":"boolean","description":"True se l'utente chiede di tagliare dove si trova il cursore anziché a un tempo assoluto."},"scope":{"type":"string","enum":["selected_clip"],"description":"Applica il taglio esclusivamente alla clip selezionata."}},"required":["timestamp"]}}},
        |  {"type":"function","function":{"name":"apply_effect","description":"Applica un effetto visivo esclusivamente alla clip selezionata.","parameters":{"type":"object","properties":{"effect":{"type":"string","enum":["ZoomIn","Pan","Shake","FadeIn","Brightness","Grayscale","Sepia","Invert","None"]},"direction":{"type":"string","enum":["LeftToRight","RightToLeft","BottomToTop","TopToBottom"],"description":"Direzione del movimento solo quando effect è 'Pan'."},"scope":{"type":"string","enum":["selected_clip"],"description":"L'effetto si applica solo sulla clip selezionata."}},"required":["effect"]}}},
        |  {"type":"function","function":{"name":"adjust_effect","description":"Modifica i parametri dell'effetto attivo esclusivamente sulla clip selezionata.","parameters":{"type":"object","properties":{"direction":{"type":"string","enum":["increase","decrease","set"]},"parameter":{"type":"string","enum":["intensity","frequency","scale","duration","brightness"]},"amount":{"type":"number"},"scope":{"type":"string","enum":["selected_clip"],"description":"La modifica si applica solo sulla clip selezionata."}},"required":["direction"]}}},
        |  {"type":"function","function":{"name":"adjust_audio_volume","description":"Modifica il volume audio (sulla clip/traccia selezionata se specificato).","parameters":{"type":"object","properties":{"direction":{"type":"string","enum":["increase","decrease","set"]},"value":{"type":"number"},"scope":{"type":"string","enum":["selected_clip","all"]}},"required":["direction"]}}},
        |  {"type":"function","function":{"name":"add_track","description":"Aggiunge una traccia video o audio.","parameters":{"type":"object","properties":{"track_type":{"type":"string","enum":["video","audio"]}},"required":["track_type"]}}},
        |  {"type":"function","function":{"name":"remove_clip","description":"Rimuove/elimina una clip video o audio.","parameters":{"type":"object","properties":{"media_type":{"type":"string","enum":["video","audio"],"description":"Specifica 'audio' se l'utente chiede di eliminare la clip audio, 'video' per la clip video, o ometti se generico."},"scope":{"type":"string","enum":["selected_clip"]}},"required":[]}}},
        |  {"type":"function","function":{"name":"move_clip","description":"Sposta la clip selezionata a un tempo assoluto o dove si trova il cursore (target_time = -1.0).","parameters":{"type":"object","properties":{"target_time":{"type":"number","description":"Posizione temporale in secondi, oppure -1.0 per spostare dove si trova il cursore."},"at_cursor":{"type":"boolean","description":"True se la destinazione è la posizione attuale del cursore."},"scope":{"type":"string","enum":["selected_clip"]}},"required":["target_time"]}}},
        |  {"type":"function","function":{"name":"snap_clips","description":"Allinea e compatta le clip adiacenti senza spazi vuoti.","parameters":{"type":"object","properties":{"scope":{"type":"string","enum":["selected_track","all_tracks"]}},"required":[]}}},
        |  {"type":"function","function":{"name":"remove_silences","description":"Compatta le clip rimuovendo i silenzi.","parameters":{"type":"object","properties":{}}}},
        |  {"type":"function","function":{"name":"fill_clip_space","description":"Allunga la clip corrente o selezionata per riempire gli spazi vuoti adiacenti senza sovrapporsi ad altre clip.","parameters":{"type":"object","properties":{"scope":{"type":"string","enum":["selected_clip","current_clip"]}},"required":[]}}},
        |  {"type":"function","function":{"name":"undo","description":"Annulla l'ultima azione.","parameters":{"type":"object","properties":{}}}},
        |  {"type":"function","function":{"name":"unknown","description":"Comando non riconosciuto.","parameters":{"type":"object","properties":{}}}}
        |]""".stripMargin

    val payload =
      s"""{
         |  "model": "${escapeJson(modelId)}",
         |  "temperature": 0.0,
         |  "tool_choice": "required",
         |  "messages": [
         |    {"role": "system", "content": "${escapeJson(systemInstruction)}"},
         |    {"role": "user", "content": "${escapeJson(cleaned)}"}
         |  ],
         |  "tools": $toolsJson
         |}""".stripMargin

    val responseBody = sendGroqCompletionWithRetry(groqKey, payload, retriesLeft = 3)
    parseGroqToolIntent(responseBody, cleaned)

  private def extractRetryDelayMs(resp: HttpResponse[String]): Long =
    val headerMs = Option(resp.headers().firstValue("retry-after").orElse(null))
      .flatMap(_.trim.toDoubleOption)
      .map(s => (s * 1000.0).toLong + 250L)

    val bodyRegex = """try again in ([0-9]+(?:\.[0-9]+)?)s""".r
    val bodyMs = bodyRegex.findFirstMatchIn(resp.body())
      .flatMap(_.group(1).toDoubleOption)
      .map(s => (s * 1000.0).toLong + 250L)

    headerMs.orElse(bodyMs).getOrElse(2000L).min(15000L).max(500L)

  private def sendGroqCompletionWithRetry(groqKey: String, payload: String, retriesLeft: Int)(using Label[AIParseError]): String =
    val request = HttpRequest.newBuilder()
      .uri(URI.create("https://api.groq.com/openai/v1/chat/completions"))
      .timeout(Duration.ofSeconds(30))
      .header("Authorization", s"Bearer $groqKey")
      .header("Content-Type", "application/json")
      .POST(HttpRequest.BodyPublishers.ofString(payload, StandardCharsets.UTF_8))
      .build()

    Try(SharedHttpClient.send(request, HttpResponse.BodyHandlers.ofString(StandardCharsets.UTF_8))) match
      case scala.util.Success(resp) if resp.statusCode() == 200 =>
        resp.body()
      case scala.util.Success(resp) if retriesLeft > 0 && resp.statusCode() == 429 =>
        Thread.sleep(extractRetryDelayMs(resp))
        sendGroqCompletionWithRetry(groqKey, payload, retriesLeft - 1)
      case scala.util.Success(resp) if retriesLeft > 0 && (resp.statusCode() == 400 || resp.statusCode() >= 500) =>
        Thread.sleep(400L)
        sendGroqCompletionWithRetry(groqKey, payload, retriesLeft - 1)
      case scala.util.Success(resp) =>
        break(AIParseError(s"Errore Groq (HTTP ${resp.statusCode()}): ${resp.body().take(250)}"))
      case scala.util.Failure(_) if retriesLeft > 0 =>
        Thread.sleep(400L)
        sendGroqCompletionWithRetry(groqKey, payload, retriesLeft - 1)
      case scala.util.Failure(err) =>
        break(AIParseError(s"Errore di rete durante la chiamata a Groq (${err.getClass.getSimpleName}: ${Option(err.getMessage).getOrElse("nessun dettaglio")})."))

  private def scoreToolCallingModel(id: String): Int =
    val lower = id.toLowerCase
    if lower.contains("whisper") || lower.contains("guard") || lower.contains("tts") || lower.contains("playai") || lower.contains("qwen") then 0
    else if lower.contains("llama-3.3-70b") then 100
    else if lower.contains("llama-3.1-8b") then 90
    else if lower.contains("llama-3.1-70b") then 85
    else if lower.contains("llama3-70b") then 75
    else if lower.contains("mixtral") then 60
    else if lower.contains("gemma2") then 55
    else GroqStoryboardPlannerCapability.scoreGroqModel(id)

  private def resolveBestToolModel(groqKey: String)(using Label[AIParseError]): String =
    val request = HttpRequest.newBuilder()
      .uri(URI.create("https://api.groq.com/openai/v1/models"))
      .timeout(Duration.ofSeconds(20))
      .header("Authorization", s"Bearer $groqKey")
      .GET()
      .build()

    val response = Try(SharedHttpClient.send(request, HttpResponse.BodyHandlers.ofString(StandardCharsets.UTF_8)))
      .orElse {
        Thread.sleep(300L)
        Try(SharedHttpClient.send(request, HttpResponse.BodyHandlers.ofString(StandardCharsets.UTF_8)))
      }
      .fold(
        err => break(AIParseError(s"Errore di rete nel recupero dei modelli Groq (${err.getClass.getSimpleName}: ${Option(err.getMessage).getOrElse("nessun dettaglio")}).")),
        identity
      )

    val body =
      if response.statusCode() == 200 then response.body()
      else break(AIParseError(s"Impossibile leggere i modelli Groq (HTTP ${response.statusCode()})."))

    val root = MiniJson.parse(body).getOrElse(
      break(AIParseError("Risposta JSON non valida dall'endpoint modelli Groq."))
    )

    val ids = for
      obj    <- root.obj.toList
      data   <- obj.get("data").flatMap(_.arr).toList
      item   <- data
      fields <- item.obj.toList
      id     <- fields.get("id").flatMap(_.str).toList
      if scoreToolCallingModel(id) > 0
    yield id

    ids.distinct
      .sortBy(id => -scoreToolCallingModel(id))
      .headOption
      .getOrElse(break(AIParseError("Nessun modello chat disponibile sul tuo account Groq.")))

  private[http] def parseGroqToolIntent(responseBody: String, rawText: String)(using Label[AIParseError]): UserIntent =
    val root = MiniJson.parse(responseBody) match
      case Right(v)  => v
      case Left(err) => break(AIParseError(s"JSON Groq non valido ($err): ${responseBody.take(250)}"))

    val toolCalls = for
      rootObj <- root.obj.toList
      choices <- rootObj.get("choices").flatMap(_.arr).toList
      first   <- choices.headOption.flatMap(_.obj).toList
      msg     <- first.get("message").flatMap(_.obj).toList
      calls   <- msg.get("tool_calls").flatMap(_.arr).toList
      call    <- calls
      callObj <- call.obj.toList
      fnObj   <- callObj.get("function").flatMap(_.obj).toList
      fnName  <- fnObj.get("name").flatMap(_.str).toList
      argsStr <- fnObj.get("arguments").flatMap(_.str).toList
    yield (fnName.trim.toLowerCase, argsStr)

    val (fnName, argsJsonStr) = toolCalls.headOption.getOrElse(
      break(AIParseError(s"Nessuna tool_call trovata nella risposta Groq: ${responseBody.take(300)}"))
    )

    val argsObj = MiniJson.parse(argsJsonStr).toOption.flatMap(_.obj).getOrElse(Map.empty)

    def parseDirection: AdjustDirection =
      argsObj.get("direction").flatMap(_.str).map(_.trim.toLowerCase) match
        case Some("decrease") => AdjustDirection.Decrease
        case Some("set")      => AdjustDirection.Set
        case _                => AdjustDirection.Increase

    val actionName =
      if fnName == "dispatch_editor_command" then
        argsObj.get("action").flatMap(_.str).map(_.trim.toLowerCase).getOrElse("unknown")
      else fnName

    actionName match
      case "generate_image" =>
        val prompt = argsObj.get("prompt").flatMap(_.str).map(_.trim).filter(_.nonEmpty).getOrElse(rawText)
        UserIntent.GenerateImage(prompt)

      case "generate_speech" =>
        val speechText = argsObj.get("text").flatMap(_.str).map(_.trim).filter(_.nonEmpty).getOrElse(rawText)
        UserIntent.GenerateSpeech(speechText)

      case "cut_clip" =>
        val atCursor =
          argsObj.get("at_cursor").flatMap(_.str).map(_.trim.toLowerCase).contains("true") ||
            argsObj.get("at_cursor").flatMap(_.double).exists(_ != 0.0)
        val ts =
          if atCursor then -1.0
          else argsObj.get("timestamp").flatMap(_.double).getOrElse(-1.0)
        UserIntent.CutClip(ts)

      case "remove_clip" =>
        val mType = argsObj.get("media_type").flatMap(_.str).map(_.trim.toLowerCase) match
          case Some("audio") => Some(TrackType.Audio)
          case Some("video") => Some(TrackType.Video)
          case _             => None
        UserIntent.RemoveClip(mType)



      case "apply_effect" =>
        val effect = argsObj.get("effect").flatMap(_.str).map(_.trim).filter(_.nonEmpty).getOrElse("ZoomIn")
        val dirOpt = argsObj.get("direction").flatMap(_.str).map(_.trim).filter(_.nonEmpty)
        val fullEffectName = if effect.equalsIgnoreCase("pan") then dirOpt.map(d => s"pan_$d").getOrElse("pan") else effect
        UserIntent.ApplyEffect(fullEffectName)

      case "adjust_effect" =>
        val param = argsObj.get("parameter").flatMap(_.str).map(_.trim.toLowerCase).filter(_.nonEmpty)
        val amount = argsObj.get("amount").flatMap(_.double)
        UserIntent.AdjustEffect(parseDirection, param, amount)

      case "adjust_audio_volume" =>
        val value = argsObj.get("value").flatMap(_.double)
        UserIntent.AdjustAudioVolume(parseDirection, value)

      case "add_track" =>
        val tType = argsObj.get("track_type").flatMap(_.str).map(_.trim.toLowerCase) match
          case Some("audio") => TrackType.Audio
          case _             => TrackType.Video
        UserIntent.AddTrack(tType)

      case "snap_clips" =>
        UserIntent.RemoveSilences

      case "fill_clip_space" =>
        UserIntent.FillClipSpace

      case "remove_silences" =>
        UserIntent.RemoveSilences

      case "undo" =>
        UserIntent.Undo

      case _ =>
        UserIntent.Unknown(rawText)