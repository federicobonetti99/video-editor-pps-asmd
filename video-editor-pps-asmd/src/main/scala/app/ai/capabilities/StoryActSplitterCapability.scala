package app.ai.capabilities

import app.ai.domain.{AIDirectorError, ActBreakdown}
import scala.util.boundary.Label

trait StoryActSplitterCapability:
  def splitIntoActs(story: String, targetActs: Int)(using Label[AIDirectorError]): ActBreakdown