error id: file://<WORKSPACE>/src/main/scala/runner/bots/BotLogic.scala:Right.
file://<WORKSPACE>/src/main/scala/runner/bots/BotLogic.scala
empty definition using pc, found symbol in pc: Right.
empty definition using semanticdb
empty definition using fallback
non-local guesses:
	 -runner/Lane.Right.
	 -runner/Lane.Right#
	 -runner/Lane.Right().
	 -Lane.Right.
	 -Lane.Right#
	 -Lane.Right().
	 -scala/Predef.Lane.Right.
	 -scala/Predef.Lane.Right#
	 -scala/Predef.Lane.Right().
offset: 3486
uri: file://<WORKSPACE>/src/main/scala/runner/bots/BotLogic.scala
text:
```scala
package runner.bots

import runner.*

/**
 * Спільна чиста фізика автопілотів
 * Стан вузла графа — це пара (смуга, стійка), не лише смуга
 */
private[bots] object BotLogic:
  final case class BotState(lane: Lane, stance: Stance)

  private val lanes: List[Lane] = List(Lane.Left, Lane.Center, Lane.Right)
  private val heights: List[Height] = List(Height.Low, Height.Mid, Height.High)

  def fromHero(hero: HeroState): BotState =
    BotState(hero.lane, hero.stance)

  /**
   * MoveLeft/MoveRight завжди переводять героя у Running
   * Під час Jumping не можна повторно стрибати або присідати
   * KeepRunning завершує стрибок і повертає Running
   */
  def transition(state: BotState, action: Action): Option[BotState] =
    action match
      case Action.MoveLeft =>
        state.lane.left.map(lane => BotState(lane, Stance.Running))
      case Action.MoveRight =>
        state.lane.right.map(lane => BotState(lane, Stance.Running))
      case Action.Jump if state.stance != Stance.Jumping =>
        Some(BotState(state.lane, Stance.Jumping))
      case Action.Duck if state.stance != Stance.Jumping =>
        Some(BotState(state.lane, Stance.Ducking))
      case Action.KeepRunning =>
        Some(BotState(state.lane, Stance.Running))
      case _ =>
        None


  def legalActions(state: BotState): List[Action] =
    val stanceActions =
      if state.stance == Stance.Jumping then List(Action.KeepRunning)
      else List(Action.KeepRunning, Action.Duck, Action.Jump)

    val leftAction = state.lane.left.map(_ => Action.MoveLeft).toList
    val rightAction = state.lane.right.map(_ => Action.MoveRight).toList
    stanceActions ++ leftAction ++ rightAction


  def isSafe(slice: TunnelSlice, state: BotState): Boolean =
    val low = slice.hasObstacleAt(state.lane, Height.Low)
    val mid = slice.hasObstacleAt(state.lane, Height.Mid)
    val high = slice.hasObstacleAt(state.lane, Height.High)

    !(low && state.stance != Stance.Jumping) &&
    !(mid && state.stance == Stance.Running) &&
    !(high && state.stance == Stance.Jumping)

  /** дія проходить лише тоді, коли її наступний стан переживає найближчий зріз*/
  def isSafeAction(observation: Observation, action: Action): Boolean =
    val state = fromHero(observation.hero)
    transition(state, action).exists { nextState =>
      observation.upcoming.headOption.forall(slice => isSafe(slice, nextState))
    }

  /** той самим порядкок пріоритетів, що й ReflexBot */
  def quickSafeAction(observation: Observation): Action =
    val state = fromHero(observation.hero)
    observation.upcoming.headOption match
      case None => Action.KeepRunning
      case Some(slice) =>
        legalActions(state)
          .find(action => transition(state, action).exists(next => isSafe(slice, next)))
          .getOrElse(Action.KeepRunning)

  /** Монети */
  def collectedCoinValue(slice: TunnelSlice, state: BotState): Int =
    state.stance match
      case Stance.Running =>
        slice.coinAt(state.lane, Height.Low).getOrElse(0) +
          slice.coinAt(state.lane, Height.Mid).getOrElse(0)
      case Stance.Jumping =>
        slice.coinAt(state.lane, Height.High).getOrElse(0)
      case Stance.Ducking =>
        slice.coinAt(state.lane, Height.Low).getOrElse(0)

  def laneDistance(first: Lane, second: Lane): Int =
    math.abs(laneIndex(first) - laneIndex(second))

  private def laneIndex(lane: Lane): Int =
    lane match
      case Lane.Left   => 0
      case Lane.Center => 1
      case Lane.Ri@@ght  => 2

  /**
   * Оцінка монет на горизонті для GreedyBot
   * Враховує, чи можна фізично дістатися до смуги
   * Це лише привабливість маршруту
   */
  def futureCoinPotential(startLane: Lane, future: List[TunnelSlice]): Int =
    future.zipWithIndex.foldLeft(0) { case (total, (slice, index)) =>
      lanes.foldLeft(total) { (laneTotal, lane) =>
        val distance = laneDistance(startLane, lane)
        if distance > index + 1 then laneTotal
        else
          val laneCoins = heights.foldLeft(0) { (coinTotal, height) =>
            coinTotal + slice.coinAt(lane, height).getOrElse(0)
          }
          laneTotal + (laneCoins * 100 / (index + distance + 2))
      }
    }

```


#### Short summary: 

empty definition using pc, found symbol in pc: Right.