package app.ai.capabilities

import app.ai.domain.{AIDirectorError, StoryAct, StoryboardPlan}
import core.model.VideoEffect
import scala.util.boundary
import scala.util.boundary.{Label, break}

final class HierarchicalStoryboardPlannerCapability(
                                                     basePlanner: StoryboardPlannerCapability,
                                                     actSplitter: StoryActSplitterCapability,
                                                     twoActsThresholdChars: Int = 650,
                                                     threeActsThresholdChars: Int = 1300,
                                                     interActDelayMillis: Long = 1500L,
                                                     maxRetriesPerAct: Int = 2
                                                   ) extends StoryboardPlannerCapability:

  override def createStoryboard(story: String)(using Label[AIDirectorError]): StoryboardPlan =
    val cleanStory = story.trim
    if cleanStory.isEmpty then
      break(AIDirectorError("La descrizione della storia non può essere vuota."))

    if cleanStory.length <= twoActsThresholdChars then
      basePlanner.createStoryboard(cleanStory)
    else
      val targetActs = if cleanStory.length > threeActsThresholdChars then 3 else 2
      val breakdown = actSplitter.splitIntoActs(cleanStory, targetActs)

      val subPlans = breakdown.acts.zipWithIndex.map { case (act, idx) =>
        if idx > 0 && interActDelayMillis > 0L then
          Thread.sleep(interActDelayMillis)
        val actPrompt = buildActPrompt(act, breakdown.acts.size, breakdown.globalStyleBible)
        executeActWithRetry(actPrompt, act.actNumber, maxRetriesPerAct)
      }

      mergeSubPlans(breakdown.globalStyleBible, subPlans)

  private def executeActWithRetry(
                                   actPrompt: String,
                                   actNumber: Int,
                                   remainingRetries: Int
                                 )(using Label[AIDirectorError]): StoryboardPlan =
    val attemptResult: StoryboardPlan | AIDirectorError = boundary:
      basePlanner.createStoryboard(actPrompt)

    attemptResult match
      case plan: StoryboardPlan => plan
      case err: AIDirectorError =>
        if remainingRetries > 0 then
          val backoffMs = Math.max(1000L, interActDelayMillis * 2)
          Thread.sleep(backoffMs)
          executeActWithRetry(actPrompt, actNumber, remainingRetries - 1)
        else
          break(AIDirectorError(s"Errore nella regia dell'Atto $actNumber: ${err.reason}"))

  private def buildActPrompt(act: StoryAct, totalActs: Int, globalStyleBible: String): String =
    val styleConstraint =
      if globalStyleBible.trim.nonEmpty then
        s"Vincolo visivo obbligatorio (mantieni identici protagonista e stile): ${globalStyleBible.trim}\n"
      else ""

    s"Atto ${act.actNumber} di $totalActs (${act.title}).\n" +
      styleConstraint +
      s"Trama di questo atto:\n${act.summary}"

  private def mergeSubPlans(globalStyleBible: String, plans: List[StoryboardPlan])(using Label[AIDirectorError]): StoryboardPlan =
    val mergedDirectives = plans.zipWithIndex.flatMap { case (plan, actIdx) =>
      plan.scenes.map { directive =>
        val normalizedEffect =
          if actIdx > 0 && directive.effect.isInstanceOf[VideoEffect.FadeIn] then
            VideoEffect.ZoomIn(targetScale = 1.15)
          else
            directive.effect
        directive.copy(effect = normalizedEffect)
      }
    }.zipWithIndex.map { case (directive, globalIdx) =>
      directive.copy(sceneNumber = globalIdx + 1)
    }

    if mergedDirectives.isEmpty then
      break(AIDirectorError("Impossibile unire gli storyboard dei singoli atti: nessuna scena prodotta."))

    val resolvedStyleBible =
      if globalStyleBible.trim.nonEmpty then globalStyleBible.trim
      else plans.map(_.styleBible.trim).find(_.nonEmpty).getOrElse("")

    StoryboardPlan(
      styleBible = resolvedStyleBible,
      scenes = mergedDirectives
    )