package runner.bots

import runner.*

/** O(1); перевіряє найближчий зріз і не пропонує миттєво смертельну дію */
class ReflexBot(seed: Long = 202L) extends CyberBot:
  override def name: String = "ReflexBot"

  override def decide(observation: Observation): Action =
    BotLogic.quickSafeAction(observation)
