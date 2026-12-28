package Debugging

import Lifecycle.With
import Mathematics.Maff
import Mathematics.Points.{Pixel, Points, Tile, TileRectangle}
import Performance.Tasks.TimedTask
import ProxyBwapi.Races.{Protoss, Terran}
import ProxyBwapi.UnitInfo.UnitInfo
import Utilities.Time.Seconds
import bwapi.MouseButton

class Camera extends TimedTask {

  withSkipsMax(0)
  withCosmetic(true)
  
  private var tweenFrom   : Pixel     = Points.middle
  private var focus       : Pixel     = With.self.startTile.center
  private var focusUnit   : UnitInfo  = _
  
  private val refocusLimit      = 96
  private var focusFrame        = -240
  private val tweenFrames       = 24
  private var impatienceFrames  = 24 * 10
  
  var obscurityByUnit   : Map[UnitInfo, Double] = Map.empty
  var visibleArea       : TileRectangle         = TileRectangle(Tile(0, 0), Tile(0, 0))
  var visibleUnits      : Set[UnitInfo]         = Set.empty

  private def totalInterest(unit: UnitInfo): Double = {
    val interestBattle    = if (fights(unit)) 100.0 else 1.0
    val obscurityUnit     = 15 * 24 + obscurityByUnit(unit)
    val interestActivity  = if (unit.training || unit.upgrading || unit.teching || unit.moving || unit.presumptiveTarget.exists(_.isEnemyOf(unit))) 3.0 else 1.0
    val interestNovelty   = if (With.framesSince(unit.frameDiscovered) < Seconds(15)() && With.units.countOurs(unit.unitClass) == 1) 5.0 else 1.0
    interestBattle * obscurityUnit * interestActivity * interestNovelty
  }

  override def onRun(budgetMs: Long): Unit = {
    // Enable autocamera until we interact with the screen
    val mousePosition = new Pixel(With.game.getMousePosition)
    if (mousePosition.x > 10 && mousePosition.x < 630 && mousePosition.y > 10 && mousePosition.y < 470) {
      With.configuration.camera = With.configuration.camera && ! With.game.getMouseState(MouseButton.M_LEFT)
      With.configuration.camera = With.configuration.camera && ! With.game.getMouseState(MouseButton.M_MIDDLE)
      With.configuration.camera = With.configuration.camera && ! With.game.getMouseState(MouseButton.M_RIGHT)
    }

    if ( ! With.configuration.camera) { return }
    if (missionHasScreen()) { return }
    val scene = if (Campaign.Campaign.active) Campaign.Campaign.plan.flatMap(_.scene) else None
    // Once only: if we put it back on every frame, the script's own way there would never end
    if (scene.isDefined) { if ( ! shown) { shown = true; show(scene.get) }; put = None; return }

    val interestGain  = 1.0 / impatienceFrames
    val interestDecay = 2 * interestGain

    obscurityByUnit = With.units.ours
      .map(unit => {
        var interest = obscurityByUnit.getOrElse(unit, 1.0)
        if (visibleUnits.contains(unit)) interest -= 5 else interest += 1
        interest = Math.max(1.0, interest)
        (unit, interest)
      }).toMap
    
    val eligibleUnits       = With.units.ours.filter(_.isNone(Protoss.Interceptor, Protoss.Scarab, Terran.SpiderMine)).filter(u => ! Campaign.Campaign.active || ! With.blackboard.wantToAttack() || With.tactics.attackSquad.units.isEmpty || With.tactics.attackSquad.units.contains(u))
    val unitInterests       = eligibleUnits.map(unit => (unit, totalInterest(unit)))
    val mostInterestingUnit = Maff.maxBy(unitInterests)(_._2)
    
    if (mostInterestingUnit.isDefined) {
      focusOn(mostInterestingUnit.get._1)
    }
  
    if (focusUnit != null && focusUnit.battle.isDefined) {
      setCameraSpeed(With.configuration.cameraDynamicSpeedSlowest)
    }
    else {
      setCameraSpeed(With.configuration.cameraDynamicSpeedFastest)
    }
    
    tween()
  
    visibleArea   = TileRectangle(With.viewport.start.tile, With.viewport.start.asPixel.add(Pixel(640, 400)).tile)
    visibleUnits  = With.units.inTileRectangle(visibleArea).filter(_.visible).toSet
  }
  
  /** Mission scripts move the screen too, and wait for it to arrive before going on, even to the victory.
    * If the screen is not where we left it, leave it alone for a while. */
  private var put         : Option[(Int, Int)] = None
  private var yieldUntil  : Int                = 0
  private var seen        : Option[(Int, Int)] = None
  private var movedAt, moves = 0
  private def missionHasScreen(): Boolean = Campaign.Campaign.active && (Campaign.Campaign.plan.exists(_.holdScreenOn.isDefined) || {
    val at = With.game.getScreenPosition
    if (put.exists(p => Math.abs(p._1 - at.x) > 32 || Math.abs(p._2 - at.y) > 32)) {
      if (With.frame >= yieldUntil) With.logger.debug(f"CAMPAIGN mission moved the screen: ours $put, now $at")
      yieldUntil = With.frame + 24 * 20
    }
    put = None
    // On a tall map the script needs longer than that to get there. While the screen still moves without us, it is not done
    if (With.frame < yieldUntil) {
      if (seen.exists(_ != (at.x, at.y))) { movedAt = With.frame; moves += 1; yieldUntil = Math.max(yieldUntil, With.frame + 24 * 10) }
      seen = Some((at.x, at.y))
      if (With.frame + 1 == yieldUntil) { With.logger.debug(f"CAMPAIGN screen at rest at $at since frame $movedAt, after $moves moves"); seen = None; moves = 0 }
    }
    With.frame < yieldUntil
  })

  // A film shows quiet stretches thirty times as fast, and a camera that moves on every four seconds of the game would flicker there
  private def fights(unit: UnitInfo): Boolean = unit.battle.exists(_.enemy.units.exists(u => u.canAttack && ! u.unitClass.isWorker))

  def focusOn(unit: UnitInfo): Unit = {
    if (With.framesSince(focusFrame) < refocusLimit) return
    if (Campaign.Campaign.filmed && focusUnit != null && focusUnit.alive && With.framesSince(focusFrame) < (if (fights(focusUnit)) 240 else if (fights(unit)) refocusLimit else 2000)) return
    focusUnit = unit
    focusFrame = With.frame
    tweenFrom = focus
  }
  
  def setCameraSpeed(speed: Int): Unit = {
    if (With.configuration.cameraDynamicSpeed) {
      With.game.setLocalSpeed(speed)
    }
  }
  
  def tween(): Unit = {
    if (focusUnit != null && focusUnit.alive) {
      focus = focusUnit.pixel
      focusUnit.battle.map(_.focus).foreach(battleFocus => focus = battleFocus.project(focusUnit.pixel, Math.max(0, focusUnit.pixelDistanceCenter(battleFocus) - 220)))
      val tweenFraction = if (Campaign.Campaign.filmed && tweenFrom.pixelDistance(focus) > 640) 1.0 else Math.max(0.0, Math.min(1.0, (With.framesSince(focusFrame) + 1).toDouble / tweenFrames))
      val tweenPoint    = tweenFrom.project(focus, tweenFrom.pixelDistance(focus) * tweenFraction)
      show(tweenPoint)
    }
  }
  private var shown = false
  private def show(tweenPoint: Pixel): Unit = {
    {
      With.viewport.centerOn(tweenPoint)
      if (Campaign.Campaign.active) {
        val x = Math.max(0, Math.min(32 * With.mapTileWidth  - 640, tweenPoint.x - With.configuration.cameraViewportWidth  / 2))
        val y = Math.max(0, Math.min(32 * With.mapTileHeight - 374, tweenPoint.y - With.configuration.cameraViewportHeight / 2))
        put = Some((x, y))
      }
    }
  }
}
