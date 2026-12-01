package app.ai.capabilities

import app.ai.domain.{AIDirectorError, StoryAct, StoryboardPlan}
import core.model.VideoEffect
import scala.util.boundary
import scala.util.boundary.{Label, break}

enum PlanningPolicy:
  case SingleCallByLength
  case HierarchicalActs

final class HierarchicalStoryboardPlannerCapability(
                                                     basePlanner: StoryboardPlannerCapability,
                                                     actSplitter: StoryActSplitterCapability,
                                                     policy: PlanningPolicy = PlanningPolicy.SingleCallByLength,
                                                     twoActsThresholdChars: Int = 650,
                                                     threeActsThresholdChars: Int = 1300,
                                                     interActDelayMillis: Long = 1500L,
                                                     maxRetriesPerAct: Int = 2
                                                   ) extends StoryboardPlannerCapability:

  override def createStoryboard(story: String)(using Label[AIDirectorError]): StoryboardPlan =
    val cleanStory = story.trim
    if cleanStory.isEmpty then
      break(AIDirectorError("Story description cannot be empty."))

    policy match
      case PlanningPolicy.SingleCallByLength =>
        val lengthScaledPrompt = buildLengthScaledPrompt(cleanStory)
        basePlanner.createStoryboard(lengthScaledPrompt)

      case PlanningPolicy.HierarchicalActs =>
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

  private def buildLengthScaledPrompt(cleanStory: String): String =
    val (minScenes, maxScenes) =
      if cleanStory.length <= twoActsThresholdChars then (4, 5)
      else if cleanStory.length <= threeActsThresholdChars then (7, 9)
      else (10, 12)

    s"Generate a complete storyboard with between $minScenes and $maxScenes distinct scenes/images covering the entire story chronologically.\n" +
      s"Story:\n$cleanStory"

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
          break(AIDirectorError(s"Error directing Act $actNumber: ${err.reason}"))

  private def buildActPrompt(act: StoryAct, totalActs: Int, globalStyleBible: String): String =
    val styleConstraint =
      if globalStyleBible.trim.nonEmpty then
        s"Mandatory visual constraint (keep protagonist and visual style identical): ${globalStyleBible.trim}\n"
      else ""

    s"Act ${act.actNumber} of $totalActs (${act.title}).\n" +
      styleConstraint +
      s"Plot for this act:\n${act.summary}"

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
      break(AIDirectorError("Cannot merge act storyboards: no scenes produced."))

    val resolvedStyleBible =
      if globalStyleBible.trim.nonEmpty then globalStyleBible.trim
      else plans.map(_.styleBible.trim).find(_.nonEmpty).getOrElse("")

    StoryboardPlan(
      styleBible = resolvedStyleBible,
      scenes = mergedDirectives
    )