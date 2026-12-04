package runner.bots

import runner.*

/**
 * Планувальник на графі досяжності Lane, Stance
 * Перевіряє кілька наступних зрізів і зменшує горизонт при падінні timeBudgetNanos
 */
class StrategicBot(seed: Long = 303L) extends CyberBot:
  private case class PlanScore(
      survived: Int,
      coinValue: Int,
      laneChanges: Int,
      stanceChanges: Int
  )

  override def name: String = "StrategicBot"

  override def decide(observation: Observation): Action =
    val state = BotLogic.fromHero(observation.hero)

    val depth =
      if observation.timeBudgetNanos >= 2_000_000L then 3
      else if observation.timeBudgetNanos >= 500_000L then 2
      else 1

    // Коли бюджет уже дуже малий, віддаємо перевагу O(1) рефлексу без алокацій дерева пошуку.
    if observation.timeBudgetNanos < 100_000L then
      BotLogic.quickSafeAction(observation)
    else
      observation.upcoming.headOption match
        case None => Action.KeepRunning
        case Some(firstSlice) =>
          val choices = BotLogic.legalActions(state).flatMap { action =>
            BotLogic.transition(state, action)
              .filter(next => BotLogic.isSafe(firstSlice, next))
              .map { next =>
                val tail = search(next, observation.upcoming.drop(1), depth - 1)
                val score = PlanScore(
                  survived = 1 + tail.survived,
                  coinValue = BotLogic.collectedCoinValue(firstSlice, next) + tail.coinValue,
                  laneChanges = (if state.lane != next.lane then 1 else 0) + tail.laneChanges,
                  stanceChanges = (if state.stance != next.stance then 1 else 0) + tail.stanceChanges
                )
                (action, score)
              }
          }

          if choices.isEmpty then BotLogic.quickSafeAction(observation)
          else
            choices.tail.foldLeft(choices.head) { case (best, candidate) =>
              if isBetter(candidate._2, best._2) then candidate else best
            }._1

  /** Шукає найкраще продовження з конкретного стану на наступних зрізах */
  private def search(
      state: BotLogic.BotState,
      slices: List[TunnelSlice],
      depth: Int
  ): PlanScore =
    if depth <= 0 || slices.isEmpty then
      PlanScore(0, 0, 0, 0)
    else
      val currentSlice = slices.head
      val continuations = BotLogic.legalActions(state).flatMap { action =>
        BotLogic.transition(state, action)
          .filter(next => BotLogic.isSafe(currentSlice, next))
          .map { next =>
            val tail = search(next, slices.tail, depth - 1)
            PlanScore(
              survived = 1 + tail.survived,
              coinValue = BotLogic.collectedCoinValue(currentSlice, next) + tail.coinValue,
              laneChanges = (if state.lane != next.lane then 1 else 0) + tail.laneChanges,
              stanceChanges = (if state.stance != next.stance then 1 else 0) + tail.stanceChanges
            )
          }
      }

      continuations.foldLeft(PlanScore(0, 0, 0, 0)) { (best, candidate) =>
        if isBetter(candidate, best) then candidate else best
      }

  /** Пріорітет: виживання на довшому горизонті > монети > стабільність маршруту */
  private def isBetter(candidate: PlanScore, current: PlanScore): Boolean =
    if candidate.survived != current.survived then candidate.survived > current.survived
    else if candidate.coinValue != current.coinValue then candidate.coinValue > current.coinValue
    else if candidate.laneChanges != current.laneChanges then candidate.laneChanges < current.laneChanges
    else candidate.stanceChanges < current.stanceChanges
