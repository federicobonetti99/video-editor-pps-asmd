package app.ai

import app.ai.capabilities.{HierarchicalStoryboardPlannerCapability, PlanningPolicy, StoryActSplitterCapability, StoryboardPlannerCapability}
import app.ai.domain.{AIDirectorError, ActBreakdown, SceneDirective, StoryAct, StoryboardPlan}
import core.model.VideoEffect
import org.scalatest.Inside.inside
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import scala.collection.mutable.ListBuffer
import scala.util.boundary
import scala.util.boundary.Label

class HierarchicalStoryboardPlannerTest extends AnyFlatSpec with Matchers:

  private final class RecordingPlanner(scenesPerCall: Int = 3) extends StoryboardPlannerCapability:
    val receivedPrompts: ListBuffer[String] = ListBuffer.empty

    override def createStoryboard(story: String)(using Label[AIDirectorError]): StoryboardPlan =
      receivedPrompts += story
      val directives = (1 to scenesPerCall).toList.map { n =>
        val effect = if n == 1 then VideoEffect.FadeIn(1.5) else VideoEffect.ZoomIn(1.15)
        SceneDirective(
          sceneNumber = n,
          shotType = "Medium",
          narration = s"Narrazione scena $n",
          visualPrompt = s"Prompt scena $n",
          effect = effect
        )
      }
      StoryboardPlan(styleBible = "Local style", scenes = directives)

  private final class StubSplitter extends StoryActSplitterCapability:
    var lastTargetActs: Int = 0

    override def splitIntoActs(story: String, targetActs: Int)(using Label[AIDirectorError]): ActBreakdown =
      lastTargetActs = targetActs
      val acts = (1 to targetActs).toList.map { idx =>
        StoryAct(idx, s"Atto $idx", s"Contenuto narrativo dell'atto $idx")
      }
      ActBreakdown(globalStyleBible = "Global Pixar 3D Style", acts = acts)

  behavior of "HierarchicalStoryboardPlannerCapability"

  it should "delegate directly to the base planner when the story is below the threshold" in {
    val recorder = new RecordingPlanner(scenesPerCall = 4)
    val splitter = new StubSplitter
    val hierarchical = new HierarchicalStoryboardPlannerCapability(
      basePlanner = recorder,
      actSplitter = splitter,
      policy = PlanningPolicy.HierarchicalActs,
      twoActsThresholdChars = 650,
      threeActsThresholdChars = 1300
    )

    val shortStory = "Un breve racconto di esplorazione spaziale sotto la soglia."
    val result = boundary:
      hierarchical.createStoryboard(shortStory)

    inside(result) {
      case plan: StoryboardPlan =>
        splitter.lastTargetActs shouldBe 0
        recorder.receivedPrompts should have size 1
        recorder.receivedPrompts.head shouldBe shortStory
        plan.scenes should have size 4
        plan.styleBible shouldBe "Local style"
    }
  }

  it should "split into 2 acts, merge scenes sequentially, and strip FadeIn from subsequent acts" in {
    val recorder = new RecordingPlanner(scenesPerCall = 3)
    val splitter = new StubSplitter
    val hierarchical = new HierarchicalStoryboardPlannerCapability(
      basePlanner = recorder,
      actSplitter = splitter,
      policy = PlanningPolicy.HierarchicalActs,
      twoActsThresholdChars = 100,
      threeActsThresholdChars = 500
    )

    val mediumStory = "A" * 200
    val result = boundary:
      hierarchical.createStoryboard(mediumStory)

    inside(result) {
      case plan: StoryboardPlan =>
        splitter.lastTargetActs shouldBe 2
        recorder.receivedPrompts should have size 2
        all(recorder.receivedPrompts) should include("Global Pixar 3D Style")

        plan.styleBible shouldBe "Global Pixar 3D Style"
        plan.scenes should have size 6
        plan.scenes.map(_.sceneNumber) shouldBe (1 to 6).toList

        plan.scenes.head.effect shouldBe a[VideoEffect.FadeIn]
        plan.scenes(3).effect shouldBe a[VideoEffect.ZoomIn]
    }
  }

  it should "split into 3 acts when the story exceeds the upper threshold" in {
    val recorder = new RecordingPlanner(scenesPerCall = 2)
    val splitter = new StubSplitter
    val hierarchical = new HierarchicalStoryboardPlannerCapability(
      basePlanner = recorder,
      actSplitter = splitter,
      policy = PlanningPolicy.HierarchicalActs,
      twoActsThresholdChars = 100,
      threeActsThresholdChars = 300
    )

    val longStory = "B" * 400
    val result = boundary:
      hierarchical.createStoryboard(longStory)

    inside(result) {
      case plan: StoryboardPlan =>
        splitter.lastTargetActs shouldBe 3
        recorder.receivedPrompts should have size 3
        plan.scenes should have size 6
        plan.scenes.map(_.sceneNumber) shouldBe (1 to 6).toList
    }
  }

  behavior of "HierarchicalStoryboardPlannerCapability (SingleCallByLength)"

  it should "make a single call with 4-5 scenes hint for short stories" in {
    val recorder = new RecordingPlanner(scenesPerCall = 4)
    val splitter = new StubSplitter
    val planner = new HierarchicalStoryboardPlannerCapability(
      basePlanner = recorder,
      actSplitter = splitter,
      policy = PlanningPolicy.SingleCallByLength,
      twoActsThresholdChars = 650,
      threeActsThresholdChars = 1300
    )

    val shortStory = "Un breve racconto di esplorazione spaziale sotto la soglia."
    val result = boundary:
      planner.createStoryboard(shortStory)

    inside(result) {
      case plan: StoryboardPlan =>
        splitter.lastTargetActs shouldBe 0
        recorder.receivedPrompts should have size 1
        recorder.receivedPrompts.head should include("between 4 and 5 distinct scenes/images")
        recorder.receivedPrompts.head should include(shortStory)
        plan.scenes should have size 4
        plan.styleBible shouldBe "Local style"
    }
  }

  it should "make a single call with 7-9 scenes hint for medium stories without splitting into acts" in {
    val recorder = new RecordingPlanner(scenesPerCall = 8)
    val splitter = new StubSplitter
    val planner = new HierarchicalStoryboardPlannerCapability(
      basePlanner = recorder,
      actSplitter = splitter,
      policy = PlanningPolicy.SingleCallByLength,
      twoActsThresholdChars = 100,
      threeActsThresholdChars = 500
    )

    val mediumStory = "A" * 200
    val result = boundary:
      planner.createStoryboard(mediumStory)

    inside(result) {
      case plan: StoryboardPlan =>
        splitter.lastTargetActs shouldBe 0
        recorder.receivedPrompts should have size 1
        recorder.receivedPrompts.head should include("between 7 and 9 distinct scenes/images")
        recorder.receivedPrompts.head should include(mediumStory)
        plan.scenes should have size 8
    }
  }

  it should "make a single call with 10-12 scenes hint for long stories without splitting into acts" in {
    val recorder = new RecordingPlanner(scenesPerCall = 11)
    val splitter = new StubSplitter
    val planner = new HierarchicalStoryboardPlannerCapability(
      basePlanner = recorder,
      actSplitter = splitter,
      policy = PlanningPolicy.SingleCallByLength,
      twoActsThresholdChars = 100,
      threeActsThresholdChars = 300
    )

    val longStory = "B" * 400
    val result = boundary:
      planner.createStoryboard(longStory)

    inside(result) {
      case plan: StoryboardPlan =>
        splitter.lastTargetActs shouldBe 0
        recorder.receivedPrompts should have size 1
        recorder.receivedPrompts.head should include("between 10 and 12 distinct scenes/images")
        recorder.receivedPrompts.head should include(longStory)
        plan.scenes should have size 11
    }
  }