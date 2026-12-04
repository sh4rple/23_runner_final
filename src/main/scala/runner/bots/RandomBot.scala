package runner.bots

import runner.*

/**
 * випадковість заборонена, бот дет fallback-рефлекс
 */

class RandomBot(seed: Long = 42L) extends CyberBot:
  override def name: String = "SafeFallbackBot"

  override def decide(observation: Observation): Action =
    BotLogic.quickSafeAction(observation)
