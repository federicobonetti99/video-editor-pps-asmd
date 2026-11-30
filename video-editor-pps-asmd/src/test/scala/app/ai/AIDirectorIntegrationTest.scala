package app.ai

import app.ai.capabilities.http.GroqStoryboardPlannerCapability
import app.ai.capabilities.mock.{MockAudioGeneratorCapability, MockImageGeneratorCapability}
import app.ai.capabilities.{AudioGeneratorCapability, ImageGeneratorCapability, StoryboardPlannerCapability}
import app.ai.domain.{AIDirectorError, AIGenerationError}
import app.ai.services.{AIDirectorService, DirectedTimelineResult}
import core.engine.TimelineEngine
import core.model.{ImageClip, Timeline, VideoEffect}
import org.scalatest.Inside.inside
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import scala.concurrent.Await
import scala.concurrent.ExecutionContext.Implicits.global
import scala.concurrent.duration.*

class AIDirectorIntegrationTest extends AnyFlatSpec with Matchers:

  private def withRealPlanner(testCode: GroqStoryboardPlannerCapability => Unit): Unit =
    sys.env.get("GROQ_API_KEY").map(_.trim).filter(_.nonEmpty) match
      case None =>
        cancel("GROQ_API_KEY environment variable not set: real director integration test skipped.")
      case Some(key) =>
        testCode(new GroqStoryboardPlannerCapability(groqKeyOpt = Some(key)))

  behavior of "AIDirector End-to-End with real Groq API"

  it should "plan a coherent storyboard via real Groq and append synchronized clips at currentTime" taggedAs IntegrationTest in withRealPlanner { realPlanner =>
    given StoryboardPlannerCapability = realPlanner
    given ImageGeneratorCapability = MockImageGeneratorCapability
    given AudioGeneratorCapability = MockAudioGeneratorCapability

    val introClip = ImageClip.create("file:///intro.png", startTime = 0.0, duration = 4.0)
    val initialTimeline = TimelineEngine.addVideoClip(Timeline.default, 1, introClip).copy(currentTime = 4.0)

    val story =
      "Un piccolo robot esploratore atterra su un pianeta ghiacciato, " +
        "attraversa una tempesta di neve, trova un fiore luminoso in una grotta " +
        "e lo riporta alla sua astronave."

    val futureResult = AIDirectorService.generateAndAppendStory(
      story = story,
      timeline = initialTimeline
    )

    val outcome = Await.result(futureResult, 45.seconds)

    inside(outcome) {
      case Right(DirectedTimelineResult(updatedTimeline, scope)) =>
        val assets = scope.orderedAssets
        assets.size should be >= 3
        assets.map(_.directive.sceneNumber) shouldBe (1 to assets.size).toList
        all(assets.map(_.directive.narration.trim)) should not be empty
        all(assets.map(_.directive.visualPrompt.trim)) should not be empty
        assets.drop(1).exists(_.directive.effect.isInstanceOf[VideoEffect.FadeIn]) shouldBe false

        val videoClips = updatedTimeline.videoTracks.head.clips
        val audioClips = updatedTimeline.audioTracks.head.clips

        videoClips should have size (1 + assets.size)
        audioClips should have size assets.size

        videoClips.head.sourceUrl shouldBe "file:///intro.png"
        videoClips.head.timing.startTime shouldBe (0.0 +- 0.001)
        videoClips(1).timing.startTime shouldBe (4.0 +- 0.001)

        videoClips.drop(1).zip(audioClips).foreach { case (vClip, aClip) =>
          vClip.timing.startTime shouldBe (aClip.timing.startTime +- 0.001)
          vClip.timing.duration should be >= aClip.timing.duration
        }
    }
  }

  it should "return a typed AIDirectorError when given an empty story" taggedAs IntegrationTest in withRealPlanner { realPlanner =>
    given StoryboardPlannerCapability = realPlanner
    given ImageGeneratorCapability = MockImageGeneratorCapability
    given AudioGeneratorCapability = MockAudioGeneratorCapability

    val futureResult = AIDirectorService.generateAndAppendStory(
      story = "   ",
      timeline = Timeline.default
    )

    val outcome = Await.result(futureResult, 10.seconds)

    inside(outcome) {
      case Left(err: AIDirectorError) =>
        err.reason.trim should not be empty
    }
  }