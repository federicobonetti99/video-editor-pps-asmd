package core.engine

import core.model.*
import java.net.{URI, URLDecoder}
import java.io.File
import java.nio.charset.StandardCharsets
import java.util.Locale

object ExportCommandBuilder:

  private def fmt(value: Double, decimals: Int = 3): String =
    String.format(Locale.US, s"%.${decimals}f", Double.box(value))

  private def extractFilePath(url: String): String =
    try
      val cleanUrl = URLDecoder.decode(url, StandardCharsets.UTF_8.name())
      val uri = URI.create(cleanUrl)
      if uri.getScheme == "file" then new File(uri).getAbsolutePath
      else cleanUrl.stripPrefix("file:")
    catch
      case _: Throwable =>
        URLDecoder.decode(url.stripPrefix("file:").stripPrefix("/"), StandardCharsets.UTF_8.name())

  private def formatEffect(effect: VideoEffect, clipDuration: Double, width: Int, height: Int, fps: Int): Option[String] =
    val safeDuration = Math.max(0.001, clipDuration)
    effect match
      case VideoEffect.None => None
      case VideoEffect.Grayscale => Some("hue=s=0")
      case VideoEffect.Sepia => Some("colorchannelmixer=.393:.769:.189:0:.349:.686:.168:0:.272:.534:.131")
      case VideoEffect.Invert => Some("negate")
      case VideoEffect.Brightness(level) =>
        val b = fmt(Math.max(-1.0, Math.min(1.0, level)))
        Some(s"eq=brightness=$b")
      case VideoEffect.FadeIn(duration) =>
        val fadeDur = Math.min(duration, safeDuration)
        Some(s"fade=t=in:st=0:d=${fmt(fadeDur)}")
      case VideoEffect.ZoomIn(targetScale) =>
        val target = Math.max(1.01, targetScale)
        val durationInFrames = Math.max(1, (safeDuration * fps).toInt)
        val zExpr = s"1.0+(${fmt(target)}-1.0)*(on/$durationInFrames)"
        Some(s"zoompan=z=$zExpr:x=iw/2-(iw/zoom/2):y=ih/2-(ih/zoom/2):d=1:s=${width}x${height}:fps=$fps")
      case VideoEffect.Pan(direction, zoomScale) =>
        val z = fmt(Math.max(1.05, zoomScale))
        val durationInFrames = Math.max(1, (safeDuration * fps).toInt)
        val pExpr = s"min(1\\,on/$durationInFrames)"
        val (xExpr, yExpr) = direction match
          case PanDirection.LeftToRight =>
            (s"'(iw-iw/$z)*(1-$pExpr)'", "'ih/2-(ih/zoom/2)'")
          case PanDirection.RightToLeft =>
            (s"'(iw-iw/$z)*$pExpr'", "'ih/2-(ih/zoom/2)'")
          case PanDirection.BottomToTop =>
            ("'iw/2-(iw/zoom/2)'", s"'(ih-ih/$z)*$pExpr'")
          case PanDirection.TopToBottom =>
            ("'iw/2-(iw/zoom/2)'", s"'(ih-ih/$z)*(1-$pExpr)'")
        Some(s"scale=iw*2:ih*2,zoompan=z=$z:x=$xExpr:y=$yExpr:d=1:s=${width}x${height}:fps=$fps")
      case VideoEffect.Shake(intensity, frequency) =>
        val resScale = Math.max(0.5, height / 720.0)
        val amp = Math.max(2.0, Math.abs(intensity) * resScale)
        val margin = Math.max(4, (Math.ceil(amp * 2.0).toInt + 1) / 2 * 2)
        val freq = Math.max(0.5, frequency)
        val wx = fmt(2.0 * Math.PI * freq, 4)
        val wy = fmt(2.0 * Math.PI * (freq * 1.3), 4)
        val ampStr = fmt(amp, 3)
        val xExpr = s"($ampStr+($ampStr*sin($wx*t)))"
        val yExpr = s"($ampStr+($ampStr*cos($wy*t)))"
        Some(s"crop=w=iw-$margin:h=ih-$margin:x=$xExpr:y=$yExpr,scale=${width}:${height}:flags=lanczos")

  def buildCommand(timeline: Timeline, settings: ExportSettings): ExportCommand =
    val videoClipsWithTrack = timeline.videoTracks.sortBy(_.id).flatMap(t => t.clips.map(c => (t.id, c)))
    val audioClipsWithTrack = timeline.audioTracks.sortBy(_.id).flatMap(t => t.clips.map(c => (t.id, c)))

    val totalDuration =
      val maxV = videoClipsWithTrack.map(_._2.endTime).maxOption.getOrElse(0.0)
      val maxA = audioClipsWithTrack.map(_._2.endTime).maxOption.getOrElse(0.0)
      Math.max(1.0, Math.max(maxV, maxA))

    val allUniqueFiles = (videoClipsWithTrack.map(_._2.sourceUrl) ++ audioClipsWithTrack.map(_._2.sourceUrl))
      .distinct
      .map(extractFilePath)

    val fileIndexMap = allUniqueFiles.zipWithIndex.toMap
    val inputArgs = allUniqueFiles.flatMap(file => Seq("-i", file))

    val baseVideoFilter = s"color=c=black:s=${settings.width}x${settings.height}:r=${settings.fps}:d=${fmt(totalDuration)}[bg0]"

    val videoFilterParts = videoClipsWithTrack.zipWithIndex.map { case ((_, clip), idx) =>
      val fileIdx = fileIndexMap(extractFilePath(clip.sourceUrl))
      val scaleFilter = s"scale=${settings.width}:${settings.height}:force_original_aspect_ratio=decrease,pad=${settings.width}:${settings.height}:(ow-iw)/2:(oh-ih)/2"

      val clipChain = clip match
        case _: ImageClip =>
          Seq(
            Some("loop=-1:1:0"),
            Some(s"fps=${settings.fps}"),
            Some(s"trim=duration=${fmt(clip.duration)}"),
            Some("setpts=PTS-STARTPTS"),
            Some(scaleFilter),
            formatEffect(clip.effect, clip.duration, settings.width, settings.height, settings.fps),
            Some(s"setpts=PTS-STARTPTS+${fmt(clip.startTime)}/TB"),
            Some("setsar=1")
          ).flatten.mkString(",")

        case _: VideoClip =>
          Seq(
            Some(s"trim=start=${fmt(clip.trimStart)}:duration=${fmt(clip.duration)}"),
            Some("setpts=PTS-STARTPTS"),
            Some(scaleFilter),
            formatEffect(clip.effect, clip.duration, settings.width, settings.height, settings.fps),
            Some(s"setpts=PTS-STARTPTS+${fmt(clip.startTime)}/TB"),
            Some("setsar=1")
          ).flatten.mkString(",")

      s"[$fileIdx:v]$clipChain[v$idx]"
    }

    val overlayChains = videoClipsWithTrack.indices.map { idx =>
      val prevBg = if idx == 0 then "[bg0]" else s"[bg$idx]"
      val clip = videoClipsWithTrack(idx)._2
      val outBg = if idx == videoClipsWithTrack.size - 1 then "[vout]" else s"[bg${idx + 1}]"
      val start = fmt(clip.startTime)
      val end = fmt(clip.endTime)
      s"$prevBg[v$idx]overlay=x=0:y=0:enable='between(t,$start,$end)'$outBg"
    }

    val (videoFilters, finalVideoOut) =
      if videoClipsWithTrack.isEmpty then
        (Seq(s"color=c=black:s=${settings.width}x${settings.height}:r=${settings.fps}:d=${fmt(totalDuration)}[vout]"), "[vout]")
      else
        (Seq(baseVideoFilter) ++ videoFilterParts ++ overlayChains, "[vout]")

    val audioFilterParts = audioClipsWithTrack.zipWithIndex.map { case ((_, clip), idx) =>
      val fileIdx = fileIndexMap(extractFilePath(clip.sourceUrl))
      val delayMs = (clip.startTime * 1000).toLong
      val trimFilter = s"atrim=start=${fmt(clip.trimStart)}:duration=${fmt(clip.duration)},asetpts=PTS-STARTPTS"
      val volumeFilter = s",volume=${fmt(clip.volume)}"
      val delayFilter = if delayMs > 0 then s",adelay=$delayMs|$delayMs" else ""

      s"[$fileIdx:a]$trimFilter$volumeFilter$delayFilter[a$idx]"
    }

    val (audioFilters, finalAudioOut) =
      if audioClipsWithTrack.isEmpty then
        (Seq(s"anullsrc=r=44100:cl=stereo:d=${fmt(totalDuration)}[aout]"), "[aout]")
      else if audioClipsWithTrack.size == 1 then
        (audioFilterParts, "[a0]")
      else
        val inputsMerged = (0 until audioClipsWithTrack.size).map(i => s"[a$i]").mkString
        val mixFilter = s"${inputsMerged}amix=inputs=${audioClipsWithTrack.size}:duration=longest:dropout_transition=0:normalize=0[aout]"
        (audioFilterParts :+ mixFilter, "[aout]")

    val allFilterChains = (videoFilters ++ audioFilters).mkString(";")
    val filterArgs = Seq("-filter_complex", allFilterChains, "-map", finalVideoOut, "-map", finalAudioOut)

    val outputArgs = Seq(
      "-y",
      "-preset", "veryfast",
      "-r", settings.fps.toString,
      "-t", fmt(totalDuration),
      settings.outputFile.getAbsolutePath
    )

    ExportCommand(
      executable = "ffmpeg",
      arguments = Seq("-loglevel", "error") ++ inputArgs ++ filterArgs ++ outputArgs
    )