package runner.bots

import runner.*

/**
 * монети
 * небезпечні на найближчому зрізі, потім оцінює монети
 */
class GreedyBot(seed: Long = 101L) extends CyberBot:
  override def name: String = "GreedyBot"

  override def decide(observation: Observation): Action =
    val state = BotLogic.fromHero(observation.hero)

    observation.upcoming.headOption match
      case None => Action.KeepRunning
      case Some(firstSlice) =>
        val safeChoices = BotLogic.legalActions(state).flatMap { action =>
          BotLogic.transition(state, action)
            .filter(next => BotLogic.isSafe(firstSlice, next))
            .map(next => (action, next))
        }

        if safeChoices.isEmpty then
          BotLogic.quickSafeAction(observation)
        else
          // За малого бюджету часу не скануємо все, беремо лише негайну винагороду
          val useHorizon = observation.timeBudgetNanos >= 500_000L
          val future = if useHorizon then observation.upcoming.drop(1) else Nil

          val scored = safeChoices.map { case (action, nextState) =>
            val immediate = BotLogic.collectedCoinValue(firstSlice, nextState) * 100
            val lookahead =
              if useHorizon then BotLogic.futureCoinPotential(nextState.lane, future)
              else 0
            (action, immediate + lookahead)
          }

          // foldLeft зберігає першу дію при рівних оцінках
          scored.tail.foldLeft(scored.head) { case (best, candidate) =>
            if candidate._2 > best._2 then candidate else best
          }._1
