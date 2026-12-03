package app.controller

import app.ai.capabilities.{AudioGeneratorCapability, HierarchicalStoryboardPlannerCapability, ImageGeneratorCapability, IntentParserCapability, StoryboardPlannerCapability}
import app.ai.capabilities.http.{EdgeAudioGeneratorCapability, GroqStoryActSplitterCapability, GroqStoryboardPlannerCapability, HttpImageGeneratorCapability, HttpIntentParserCapability}
import app.ai.domain.*
import app.ai.services.{AIActionOutcome, AIDirectorService, AITimelineService}
import app.utils.{ImportedMedia, MediaImporter}
import app.view.TimelineView
import app.view.components.{ActiveAudioTrackInfo, SelectedClip}
import core.engine.*
import core.model.*
import scalafx.Includes.*
import scalafx.animation.AnimationTimer
import scalafx.application.Platform

import java.util.concurrent.atomic.AtomicReference
import scala.concurrent.ExecutionContext.Implicits.global
import scala.concurrent.Future
import scala.util.{Failure, Success, boundary}

private case class ControllerState(
                                    history: History[Timeline],
                                    currentTime: Double = 0.0,
                                    playerState: PlayerState = Paused,
                                    lastFrameTimeNanos: Long = 0L
                                  ):
  def timeline: Timeline = history.current

class TimelineController:

  private val state = new AtomicReference[ControllerState](
    ControllerState(
      history = History(current = Timeline.default)
    )
  )

  private val intentParser: IntentParserCapability = new HttpIntentParserCapability()
  private val imageGenerator: ImageGeneratorCapability = new HttpImageGeneratorCapability()
  private val audioGenerator: AudioGeneratorCapability = new EdgeAudioGeneratorCapability()
  private val storyboardPlanner: StoryboardPlannerCapability = new HierarchicalStoryboardPlannerCapability(
    basePlanner = new GroqStoryboardPlannerCapability(),
    actSplitter = new GroqStoryActSplitterCapability()
  )

  val view: TimelineView = new TimelineView(
    onDeleteRequested = () => handleDelete(),
    onCutRequested = cursorTime => handleCut(cursorTime),
    onSnapRequested = () => handleSnap(),
    onFillSpaceRequested = () => handleFillSpace(),
    onTogglePlaybackRequested = () => handleTogglePlayback(),
    onTimeChanged = newCursorTime => handleTimeChanged(newCursorTime),
    onImportRequested = () => handleImport(),
    onExportRequested = () => handleExport(),
    onUndoRequested = () => handleUndo(),
    onRedoRequested = () => handleRedo(),
    onVideoTimeUpdated = _ => (),
    onClipSelected = _ => (),
    onClipMoved = (clip, targetTrackId, newTime) => handleClipMoved(clip, targetTrackId, newTime),
    onEffectSelected = handleEffectApplied,
    onAudioVolumeChanged = volume => handleAudioVolumeChanged(volume),
    onAddVideoTrackRequested = () => handleAddVideoTrack(),
    onAddAudioTrackRequested = () => handleAddAudioTrack(),
    onAICommandRequested = command => handleAICommand(command),
    onAIStoryRequested = story => handleAIStory(story)
  )

  private val inputHandler = new InputHandler(
    onTogglePlayback = () => handleTogglePlayback(),
    onUndo = () => handleUndo(),
    onRedo = () => handleRedo(),
    onDeleteSelected = () => handleDelete()
  )

  view.onKeyReleased = (event: scalafx.scene.input.KeyEvent) => inputHandler.handleKeyEvent(event)

  private val masterTimer: AnimationTimer = AnimationTimer: now =>
    val current = state.get()
    if current.lastFrameTimeNanos > 0L then
      val deltaSeconds = (now - current.lastFrameTimeNanos) / 1e9
      current.playerState match
        case Playing(speed) =>
          val updatedTime = current.currentTime + (deltaSeconds * speed)
          val totalDuration = totalTimelineDuration

          if totalDuration > 0.0 && updatedTime >= totalDuration then
            state.set(current.copy(currentTime = totalDuration, playerState = Paused, lastFrameTimeNanos = 0L))
            view.updateTimelineTime(totalDuration)
            masterTimer.stop()
            syncMediaPlayback()
          else
            val prevVideo = getActiveVideoClip()
            val prevAudios = getActiveAudioClips()
            state.set(current.copy(currentTime = updatedTime, lastFrameTimeNanos = now))
            view.updateTimelineTime(updatedTime)

            val currVideo = getActiveVideoClip()
            val currAudios = getActiveAudioClips()

            val hasDynamicEffect = currVideo.exists { c =>
              c.effect match
                case VideoEffect.ZoomIn(_) | VideoEffect.Shake(_, _) | VideoEffect.FadeIn(_) | VideoEffect.Pan(_, _) => true
                case _ => false
            }

            if prevVideo != currVideo || prevAudios != currAudios || hasDynamicEffect then
              syncMediaPlayback()
        case Paused =>
          masterTimer.stop()
          state.set(current.copy(lastFrameTimeNanos = 0L))
    else
      state.set(current.copy(lastFrameTimeNanos = now))

  private def updateTimelineState(newTimeline: Timeline): Unit =
    val current = state.get()
    val newHistory = current.history.push(newTimeline)
    state.set(current.copy(history = newHistory))
    view.render(newTimeline)
    view.updateHistoryControls(newHistory.canUndo, newHistory.canRedo)
    syncMediaPlayback()

  private def handleUndo(): Unit =
    val current = state.get()
    if current.history.canUndo then
      val newHistory = current.history.undo()
      state.set(current.copy(history = newHistory))
      view.selectClip(None)
      view.render(newHistory.current)
      view.updateHistoryControls(newHistory.canUndo, newHistory.canRedo)
      syncMediaPlayback()

  private def handleRedo(): Unit =
    val current = state.get()
    if current.history.canRedo then
      val newHistory = current.history.redo()
      state.set(current.copy(history = newHistory))
      view.selectClip(None)
      view.render(newHistory.current)
      view.updateHistoryControls(newHistory.canUndo, newHistory.canRedo)
      syncMediaPlayback()

  private def findVideoTrack(id: Int): Option[VideoTrack] =
    state.get().timeline.videoTracks.find(_.id == id)

  private def findAudioTrack(id: Int): Option[AudioTrack] =
    state.get().timeline.audioTracks.find(_.id == id)

  private def getActiveVideoClip(): Option[VisualClip] =
    val current = state.get()
    current.timeline.videoTracks
      .sortBy(_.id)
      .reverse
      .flatMap(_.clips)
      .find(_.containsTime(current.currentTime))

  private def getActiveAudioClips(): List[AudioClip] =
    val current = state.get()
    current.timeline.audioTracks
      .flatMap(_.clips.find(_.containsTime(current.currentTime)))

  private def syncMediaPlayback(): Unit =
    val current = state.get()
    val isPlaying = current.playerState match
      case Playing(_) => true
      case Paused     => false

    getActiveVideoClip() match
      case Some(clip) =>
        view.updatePreview(
          Some(clip.sourceUrl),
          clip.relativeTimeAt(current.currentTime),
          isPlaying,
          clip.effect,
          clip.duration
        )
      case None =>
        view.updatePreview(None, 0.0, false, VideoEffect.None, 0.0)

    val activeAudiosInfo = getActiveAudioClips().map: clip =>
      ActiveAudioTrackInfo(
        sourceUrl = clip.sourceUrl,
        relativeTimeSeconds = clip.relativeTimeAt(current.currentTime),
        volume = clip.volume
      )

    view.updateAudio(activeAudiosInfo, isPlaying)

  private def totalTimelineDuration: Double =
    val current = state.get()
    val maxVideo = current.timeline.videoTracks.flatMap(_.clips).map(_.endTime).maxOption.getOrElse(0.0)
    val maxAudio = current.timeline.audioTracks.flatMap(_.clips).map(_.endTime).maxOption.getOrElse(0.0)
    Math.max(maxVideo, maxAudio)

  private def handleTogglePlayback(): Unit =
    val current = state.get()
    val totalDuration = totalTimelineDuration
    val targetTime = if totalDuration > 0.0 && current.currentTime >= totalDuration then
      view.updateTimelineTime(0.0)
      0.0
    else current.currentTime

    val nextState = current.playerState match
      case Paused     => Playing(speed = 1.0)
      case Playing(_) => Paused

    state.set(current.copy(currentTime = targetTime, playerState = nextState, lastFrameTimeNanos = 0L))

    nextState match
      case Playing(_) =>
        masterTimer.start()
      case Paused =>
        masterTimer.stop()

    syncMediaPlayback()

  private def handleImport(): Unit =
    Option(view.delegate.getScene).flatMap(s => Option(s.getWindow)).foreach { currentWindow =>
      MediaImporter.chooseGenericMedia(currentWindow).foreach {
        case ImportedMedia.Video(file, duration) =>
          val current = state.get()
          val fileUrl = file.toURI.toString
          val targetVideoTrackId = current.timeline.videoTracks.headOption.map(_.id).getOrElse(1)
          val targetAudioTrackId = current.timeline.audioTracks.headOption.map(_.id).getOrElse(1)

          val importedClip = VideoClip(
            sourceUrl = fileUrl,
            sourceLength = duration,
            startTime = current.currentTime,
            trimStart = 0.0,
            duration = duration,
            effect = VideoEffect.None
          )

          val updatedTimeline = TimelineEngine.importVideoWithAudio(
            timeline = current.timeline,
            videoTrackId = targetVideoTrackId,
            audioTrackId = targetAudioTrackId,
            videoClip = importedClip
          )
          updateTimelineState(updatedTimeline)

        case ImportedMedia.Audio(file, duration) =>
          val current = state.get()
          val fileUrl = file.toURI.toString
          val targetAudioTrackId = current.timeline.audioTracks.lift(1).orElse(current.timeline.audioTracks.headOption).map(_.id).getOrElse(1)

          val importedClip = AudioClip(
            sourceUrl = fileUrl,
            sourceLength = duration,
            startTime = current.currentTime,
            trimStart = 0.0,
            duration = duration
          )

          val updatedTimeline = TimelineEngine.addAudioClip(
            timeline = current.timeline,
            trackId = targetAudioTrackId,
            clip = importedClip
          )
          updateTimelineState(updatedTimeline)

        case ImportedMedia.Image(file, defaultDuration) =>
          val current = state.get()
          val fileUrl = file.toURI.toString
          val targetVideoTrackId = current.timeline.videoTracks.headOption.map(_.id).getOrElse(1)

          val imageClip = ImageClip.create(
            sourceUrl = fileUrl,
            startTime = current.currentTime,
            duration = defaultDuration,
            effect = VideoEffect.None
          )

          val updatedTimeline = TimelineEngine.addVideoClip(
            timeline = current.timeline,
            trackId = targetVideoTrackId,
            clip = imageClip
          )
          updateTimelineState(updatedTimeline)
      }
    }

  private def handleAICommand(command: String): Unit =
    given IntentParserCapability = intentParser
    given ImageGeneratorCapability = imageGenerator
    given AudioGeneratorCapability = audioGenerator

    val current = state.get()
    val targetTrackId = current.timeline.videoTracks.headOption.map(_.id).getOrElse(1)
    val timelineAtCursor = current.timeline.copy(currentTime = current.currentTime)

    Future {
      boundary[AIGenerationError | AIParseError | AIActionOutcome]:
        AITimelineService.processAndApply(
          command = command,
          timeline = timelineAtCursor,
          trackId = targetTrackId
        )
    }.onComplete {
      case Success(AIActionOutcome.UpdatedTimeline(updatedTimeline)) =>
        Platform.runLater {
          updateTimelineState(updatedTimeline)
        }
      case Success(AIActionOutcome.TriggerUndo) =>
        Platform.runLater {
          handleUndo()
        }
      case Success(err: AIParseError) =>
        Platform.runLater {
          view.notifyExportError(err.reason)
        }
      case Success(err: AIGenerationError) =>
        Platform.runLater {
          view.notifyExportError(err.reason)
        }
      case Failure(ex) =>
        Platform.runLater {
          view.notifyExportError(Option(ex.getMessage).getOrElse("Errore imprevisto IA"))
        }
    }

  private def handleAIStory(story: String): Unit =
    given StoryboardPlannerCapability = storyboardPlanner
    given ImageGeneratorCapability = imageGenerator
    given AudioGeneratorCapability = audioGenerator

    val current = state.get()
    val targetTrackId = current.timeline.videoTracks.headOption.map(_.id).getOrElse(1)
    val timelineAtCursor = current.timeline.copy(currentTime = current.currentTime)

    view.setDirectorStatus("Pianificazione storyboard e rendering scene...")

    AIDirectorService
      .generateAndAppendStory(
        story = story,
        timeline = timelineAtCursor,
        trackId = targetTrackId
      )
      .onComplete {
        case Success(Right(directed)) =>
          Platform.runLater {
            updateTimelineState(directed.timeline)
            view.notifyDirectorSuccess(directed.scope.orderedAssets)
          }
        case Success(Left(err: AIDirectorError)) =>
          Platform.runLater {
            view.notifyDirectorError(err.reason)
          }
        case Success(Left(err: AIGenerationError)) =>
          Platform.runLater {
            view.notifyDirectorError(err.reason)
          }
        case Failure(ex) =>
          Platform.runLater {
            view.notifyDirectorError(Option(ex.getMessage).getOrElse("Errore imprevisto del Regista AI"))
          }
      }

  private def handleExport(): Unit =
    view.askExportDestination().foreach { targetFile =>
      val current = state.get()
      val settings = ExportSettings(outputFile = targetFile)
      val exporter = VideoExporter()
      val dialogOpt = view.createExportProgressDialog()

      dialogOpt.foreach(_.show())

      Future {
        exporter.exportVideo(
          timeline = current.timeline,
          settings = settings,
          onProgress = fraction => dialogOpt.foreach(_.updateProgress(fraction))
        )
      }.flatMap(res => Future.fromTry(res)).onComplete {
        case Success(file) =>
          dialogOpt.foreach(_.close())
          view.notifyExportSuccess(file)
        case Failure(exception) =>
          dialogOpt.foreach(_.close())
          view.notifyExportError(exception.getMessage)
      }
    }

  private def handleAddVideoTrack(): Unit =
    val updatedTimeline = TimelineEngine.addVideoTrack(state.get().timeline)
    updateTimelineState(updatedTimeline)

  private def handleAddAudioTrack(): Unit =
    val updatedTimeline = TimelineEngine.addAudioTrack(state.get().timeline)
    updateTimelineState(updatedTimeline)

  private def handleDelete(): Unit =
    val updatedTimeline = calculateTimelineAfterDelete()
    view.selectClip(None)
    updateTimelineState(updatedTimeline)

  private def handleCut(cursorTime: Double): Unit =
    val updatedTimeline = calculateTimelineAfterCut(cursorTime)
    updateTimelineState(updatedTimeline)

  private def handleSnap(): Unit =
    val updatedTimeline = TimelineEngine.snapAllTracks(state.get().timeline)
    updateTimelineState(updatedTimeline)

  private def handleFillSpace(): Unit =
    val current = state.get()
    view.getSelectedClip match
      case Some(SelectedClip.SelectedVideo(trackId, selVideo)) =>
        findVideoTrack(trackId).foreach { track =>
          val idx = track.clips.indexWhere(_.isSameAs(selVideo))
          if idx != -1 then
            val updatedTimeline = TimelineEngine.fillClipSpace(current.timeline, trackId, idx)
            val updatedClipOpt = updatedTimeline.videoTracks
              .find(_.id == trackId)
              .flatMap(_.clips.find(_.isSameAs(selVideo)))
            view.selectClip(updatedClipOpt.map(c => SelectedClip.SelectedVideo(trackId, c)))
            updateTimelineState(updatedTimeline)
        }
      case _ => ()

  private def handleClipMoved(clip: MediaClip, targetTrackId: Int, newTime: Double): Unit =
    val current = state.get()
    val updatedTimeline = TimelineEngine.moveClipToTrack(current.timeline, clip, targetTrackId, newTime)
    updateTimelineState(updatedTimeline)

  private def handleTimeChanged(newCursorTime: Double): Unit =
    state.set(state.get().copy(currentTime = newCursorTime))
    syncMediaPlayback()

  private def handleEffectApplied(effect: VideoEffect): Unit =
    val current = state.get()
    view.getSelectedClip match
      case Some(SelectedClip.SelectedVideo(trackId, selVideo)) =>
        findVideoTrack(trackId).foreach { track =>
          val idx = track.clips.indexWhere(_.isSameAs(selVideo))
          if idx != -1 then
            val updatedTimeline = TimelineEngine.applyEffectToVideoClip(current.timeline, trackId, idx, effect)
            val updatedClip = track.clips(idx).withEffect(effect)
            view.selectClip(Some(SelectedClip.SelectedVideo(trackId, updatedClip)))
            updateTimelineState(updatedTimeline)
        }
      case _ => ()

  private def handleAudioVolumeChanged(volume: Double): Unit =
    val current = state.get()
    view.getSelectedClip match
      case Some(SelectedClip.SelectedAudio(trackId, selAudio)) =>
        findAudioTrack(trackId).foreach: track =>
          val idx = track.clips.indexWhere(_.isSameAs(selAudio))
          if idx != -1 then
            val updatedTimeline = TimelineEngine.applyVolumeToAudioClip(current.timeline, trackId, idx, volume)
            val updatedClip = track.clips(idx).copy(volume = volume)
            view.selectClip(Some(SelectedClip.SelectedAudio(trackId, updatedClip)))
            updateTimelineState(updatedTimeline)
      case _ => ()

  private def calculateTimelineAfterDelete(): Timeline =
    val current = state.get()
    view.getSelectedClip match
      case Some(SelectedClip.SelectedVideo(trackId, selVideo)) =>
        findVideoTrack(trackId).fold(current.timeline) { track =>
          val idx = track.clips.indexWhere(_.isSameAs(selVideo))
          if idx != -1 then TimelineEngine.removeVideoClip(current.timeline, trackId, idx)
          else current.timeline
        }

      case Some(SelectedClip.SelectedAudio(trackId, selAudio)) =>
        findAudioTrack(trackId).fold(current.timeline) { track =>
          val idx = track.clips.indexWhere(_.isSameAs(selAudio))
          if idx != -1 then TimelineEngine.removeAudioClip(current.timeline, trackId, idx)
          else current.timeline
        }

      case None =>
        val timelineAfterVideo = current.timeline.videoTracks.foldLeft(current.timeline) { (acc, track) =>
          val videoIdx = track.clips.indexWhere(_.containsTime(current.currentTime))
          if videoIdx != -1 then TimelineEngine.removeVideoClip(acc, track.id, videoIdx)
          else acc
        }

        current.timeline.audioTracks.foldLeft(timelineAfterVideo) { (acc, track) =>
          val audioIdx = track.clips.indexWhere(_.containsTime(current.currentTime))
          if audioIdx != -1 then TimelineEngine.removeAudioClip(acc, track.id, audioIdx)
          else acc
        }

  private def calculateTimelineAfterCut(cursorTime: Double): Timeline =
    val current = state.get()
    view.getSelectedClip match
      case Some(SelectedClip.SelectedVideo(trackId, selVideo)) =>
        findVideoTrack(trackId).fold(current.timeline) { track =>
          val idx = track.clips.indexWhere(_.isSameAs(selVideo))
          track.clips.lift(idx)
            .filter(_.containsTime(cursorTime))
            .fold(current.timeline)(c => TimelineEngine.cutVideoClip(current.timeline, trackId, idx, cursorTime - c.startTime))
        }

      case Some(SelectedClip.SelectedAudio(trackId, selAudio)) =>
        findAudioTrack(trackId).fold(current.timeline) { track =>
          val idx = track.clips.indexWhere(_.isSameAs(selAudio))
          track.clips.lift(idx)
            .filter(_.containsTime(cursorTime))
            .fold(current.timeline)(c => TimelineEngine.cutAudioClip(current.timeline, trackId, idx, cursorTime - c.startTime))
        }

      case None =>
        val videoCutTimeline = current.timeline.videoTracks.foldLeft(current.timeline) { (acc, track) =>
          val videoIdx = track.clips.indexWhere(_.containsTime(cursorTime))
          if videoIdx != -1 then
            TimelineEngine.cutVideoClip(acc, track.id, videoIdx, cursorTime - track.clips(videoIdx).startTime)
          else acc
        }

        current.timeline.audioTracks.foldLeft(videoCutTimeline) { (acc, track) =>
          val audioIdx = track.clips.indexWhere(_.containsTime(cursorTime))
          if audioIdx != -1 then
            TimelineEngine.cutAudioClip(acc, track.id, audioIdx, cursorTime - track.clips(audioIdx).startTime)
          else acc
        }

  view.render(state.get().timeline)
  view.updateHistoryControls(canUndo = false, canRedo = false)
  syncMediaPlayback()