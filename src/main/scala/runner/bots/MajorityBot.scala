package runner.bots

import runner.*

/**
 * MISD-арбітр: три незалежні голоси, Safety Veto до підрахунку, безпечний tie-break
 */

class MajorityBot(val bots: List[CyberBot]) extends CyberBot:

  def this(seed: Long = 2026L) = this(List(
    new GreedyBot(seed + 101L),
    new ReflexBot(seed + 202L),
    new StrategicBot(seed + 303L)
  ))

  override def name: String = "MajorityEnsembleBot"

  override def decide(observation: Observation): Action =
    // На критично малому бюджеті не витрачаємо час —> O(1) рефлекс
    if observation.timeBudgetNanos < 100_000L then
      BotLogic.quickSafeAction(observation)
    else
      // усі алгоритми отримують один і той самий immutable Observation
      val votes = bots.map(_.decide(observation))

      // Safety Veto. смертельні/нелегальні на найближчому зрізі голоси не беруть участі
      val safeVotes = votes.filter(action => BotLogic.isSafeAction(observation, action))

      // Пошук більшості без опори на порядок ітерації Map
      val majority = safeVotes.find(action => safeVotes.count(_ == action) >= 2)

      majority.getOrElse {
        // За 1:1:1 або відсутності більшості пріоритет  Reflex, потім Strategic
        // Greedy може перемогти коли він є єдиним безпечним голосом
        val reflexVote = votes.lift(1).filter(action => BotLogic.isSafeAction(observation, action))
        val strategicVote = votes.lift(2).filter(action => BotLogic.isSafeAction(observation, action))

        reflexVote
          .orElse(strategicVote)
          .orElse(safeVotes.headOption)
          .getOrElse(BotLogic.quickSafeAction(observation))
      }
