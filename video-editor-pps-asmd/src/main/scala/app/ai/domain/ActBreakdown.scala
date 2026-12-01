package app.ai.domain

final case class StoryAct(
                           actNumber: Int,
                           title: String,
                           summary: String
                         )

final case class ActBreakdown(
                               globalStyleBible: String,
                               acts: List[StoryAct]
                             )