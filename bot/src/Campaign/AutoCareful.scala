package Campaign

import Lifecycle.With
import bwapi.{TechType, UnitType}
import mjson.Json

import scala.collection.JavaConverters._
import scala.collection.mutable

/** For a small party with a storm caster, no base and no workers: the bot makes itself a "careful" plan (Careful.scala)
  * from the brief.
  *
  * The route goes to whoever must be found or brought, by the consoles that open the doors on the way and no others,
  * and keeps away from where the map put the enemy. If coming near some place wakes a horde, the party fetches the
  * friends that stand nearest before it and uses the "spread" way: friends stand far apart, one wakes the horde, and
  * the rest run for the goal.
  */
object AutoCareful {

  /** A place in tiles. */
  private type Place = (Int, Int)
  private def pair(json: Json): Place = (json.at(0).asInteger.intValue, json.at(1).asInteger.intValue)

  /** Nested lists and pairs, as JSON lists. */
  private def list(items: Iterable[Any]): Json = Json.make(items
    .map {
      case inner: Iterable[_] => list(inner.asInstanceOf[Iterable[Any]])
      case (a, b)             => list(Vector(a, b))
      case other              => other.asInstanceOf[AnyRef]
    }
    .toVector
    .asJava)

  private case class Box(left: Int, top: Int, right: Int, bottom: Int) {
    def has(place: Place): Boolean =
      place._1 >= left && place._1 <= right && place._2 >= top && place._2 <= bottom
    def middle: Place = ((left + right) / 2, (top + bottom) / 2)
  }
  private def box(json: Json): Box =
    Box(json.at(0).asInteger, json.at(1).asInteger, json.at(2).asInteger, json.at(3).asInteger)
  private def far(a: Place, b: Place): Double = Math.hypot(a._1 - b._1, a._2 - b._2)

  /** The plan, or nothing if this is not such a mission or no way to the goal can be found. */
  def plan(brief: Json): Option[Json] = {
    val ours =
      With.game.self.getUnits.asScala.filter(u => !u.getType.isBuilding && u.getType.canMove).toVector
    val rescue = brief
      .at("rescue")
      .asJsonList
      .asScala
      .map(friend =>
        (UnitType.values.find(_.ordinal == friend.at("unit").asInteger).orNull, pair(friend.at("tile")))
      )
      .filter(_._1 != null)
      .toVector
    def caster(kind: UnitType): Boolean = kind.isHero && kind.abilities.contains(TechType.Psionic_Storm)
    if (
      brief.at("startsWithBase").asBoolean || brief.at("rescueBases").asJsonList.size > 0 || ours.isEmpty
      || ours.exists(_.getType.isWorker) || !brief.has("sleepers")
      || !(ours.exists(u => caster(u.getType)) || rescue.exists(friend =>
        caster(friend._1) && ours.exists(u => far(friend._2, (u.getTilePosition.x, u.getTilePosition.y)) < 12)
      ))
    ) return None

    // The map in walkable cells of 8 pixels, four to a tile
    val sleepers = brief
      .at("sleepers")
      .asJsonList
      .asScala
      .map(_.asJsonList.asScala.map(_.asInteger.intValue).toVector)
      .toVector
    val width  = 4 * With.game.mapWidth
    val height = 4 * With.game.mapHeight
    val open   = Array.tabulate(width * height)(i => With.game.isWalkable(i % width, i / width))
    // Wide enough for a Zealot
    val room = Array.tabulate(width * height)(i => {
      val x = i % width
      val y = i / width
      x > 0 && y > 0 && x < width - 1 && y < height - 1 &&
      (-1 to 1).forall(dx => (-1 to 1).forall(dy => open(x + dx + (y + dy) * width)))
    })
    // How dangerous each tile is: the more sleepers near it, the worse
    val risk = new Array[Float](width * height / 16)
    for (sleeper <- sleepers; dx <- -7 to 7; dy <- -7 to 7) {
      val x    = sleeper(0) / 32 + dx
      val y    = sleeper(1) / 32 + dy
      val away = Math.hypot(dx, dy)
      if (away <= 7 && x >= 0 && y >= 0 && x < width / 4 && y < height / 4)
        risk(x + y * width / 4) += (0.25 * (1 - away / 8)).toFloat
    }

    // What standing somewhere does elsewhere: open doors, or bring an ambush
    val triggers                                   = brief.at("triggers").asJsonList.asScala.toVector
    val me                                         = brief.at("me").asInteger.intValue
    def places(trigger: Json): Vector[(Box, Json)] = trigger
      .at("if")
      .asJsonList
      .asScala
      .filter(c =>
        c.at("is").isString && c.at("is").asString == "bring" && c.at("at") != null && !c.at("at").isNull
      )
      .map(c => (box(c.at("at").at("box")), c.at("unit")))
      .toVector
    def acts(trigger: Json, what: String): Vector[Json] = trigger
      .at("then")
      .asJsonList
      .asScala
      .filter(action => action.at("do").isString && action.at("do").asString == what)
      .toVector
    // Each console with a door that it opens
    val consoles = triggers
      .flatMap(trigger =>
        places(trigger)
          .map(_._1)
          .flatMap(console =>
            acts(trigger, "doodad")
              .filter(action => action.at("at") != null && !action.at("at").isNull)
              .map(action => (console, box(action.at("at").at("box"))))
              .filter(both => both._1 != both._2)
          )
      )
      .distinct
    // Each place that brings an ambush, with the kind of unit that sets it off
    val ambushes = triggers
      .flatMap(trigger =>
        places(trigger)
          .filter(_._2.isNumber)
          .filter(_ =>
            acts(trigger, "create")
              .exists(action => !action.at("players").asJsonList.asScala.exists(_.asInteger.intValue == me))
          )
      )
      .map(place => (place._1, place._2.asInteger.intValue))
      .filter(_._2 < 106)

    /** The way between two tiles, as tiles about six apart, with these doors shut. */
    def way(from: Place, to: Place, shut: Seq[Box]): Option[Vector[Place]] = {
      def passable(i: Int): Boolean      = room(i) && !shut.exists(_.has((i % width / 4, i / width / 4)))
      def snap(tile: Place): Option[Int] = {
        val near = for (
          x <- Math.max(0, 4 * tile._1 - 16) until Math.min(width, 4 * tile._1 + 20);
          y <- Math.max(0, 4 * tile._2 - 16) until Math.min(height, 4 * tile._2 + 20)
          if passable(x + y * width)
        ) yield x + y * width
        if (near.isEmpty) None
        else Some(near.minBy(i => Math.hypot(i % width - 4 * tile._1 - 2, i / width - 4 * tile._2 - 2)))
      }
      for (
        start <- snap(from);
        goal  <- snap(to);
        path  <- {
          val cost  = Array.fill(width * height)(Double.MaxValue)
          val back  = Array.fill(width * height)(-1)
          val queue = mutable.PriorityQueue.empty[(Double, Int)](Ordering.by[(Double, Int), Double](-_._1))
          cost(start) = 0
          queue.enqueue((0.0, start))
          var done = false
          while (queue.nonEmpty && !done) {
            val (sofar, i) = queue.dequeue()
            if (i == goal) done = true
            else if (sofar <= cost(i))
              for (dx <- -1 to 1; dy <- -1 to 1 if dx != 0 || dy != 0) {
                val j = i + dx + dy * width
                if (j >= 0 && j < width * height && passable(j)) {
                  val total =
                    sofar + Math.hypot(dx, dy) * (1 + risk(j % width / 4 + j / width / 4 * (width / 4)))
                  if (total < cost(j)) {
                    cost(j) = total
                    back(j) = i
                    queue.enqueue((total, j))
                  }
                }
              }
          }
          if (!done) None
          else {
            val cells = new mutable.ArrayBuffer[Int]
            var i     = goal
            while (i >= 0) {
              cells += i
              i = back(i)
            }
            Some(cells.reverse.toVector)
          }
        }
      ) yield path.indices
        .by(24)
        .drop(1)
        .map(k => (path(k) % width / 4, path(k) / width / 4))
        .toVector
        .filter(far(_, to) > 3) :+ to
    }

    val start = (ours.head.getTilePosition.x, ours.head.getTilePosition.y)
    val goal  = brief
      .at("plans")
      .at(0)
      .asJsonList
      .asScala
      .flatMap(g =>
        if (g.has("box")) Some(box(g.at("box")).middle)
        else if (g.has("tiles")) g.at("tiles").asJsonList.asScala.headOption.map(pair)
        else None
      )
      .lastOption
    goal.flatMap(end => {
      var at    = start
      var shut  = consoles.map(_._2).distinct
      var route = Vector(start)
      var touch = Vector.empty[Place]
      var ok    = true
      var last  = false
      while (ok && !last) way(at, end, shut) match {
        case Some(rest) =>
          route = route ++ rest
          // A horde sleeps on the way: before it wakes, fetch the friends who stand nearest, unless their kind sets off
          // ambushes farther on
          val wakes = brief
            .at("wakes")
            .asJsonList
            .asScala
            .filter(_.at("units").asInteger >= 20)
            .map(wake => box(wake.at("box")))
            .filter(b => route.exists(b.has))
            .toVector
          val wakeAt  = wakes.headOption.map(b => route.indexWhere(b.has)).getOrElse(0)
          val traps   = ambushes.filter(ambush => route.drop(wakeAt).exists(ambush._1.has)).map(_._2).toSet
          val friends = rescue
            .filter(friend =>
              !friend._1.isBuilding && friend._1.canMove
                && route.slice(wakeAt - 12, wakeAt).exists(far(_, friend._2) < 20) &&
                !traps(friend._1.ordinal)
            )
            .map(_._2)
          var hold  = Option.empty[Place]
          var after = Vector.empty[Place]
          if (friends.nonEmpty) {
            val meeting = friends.minBy(friend => friends.map(far(friend, _)).sum)
            val from    = (Math.max(0, wakeAt - 12) until wakeAt).minBy(i => far(route(i), meeting))
            val next    = (wakeAt until route.size)
              .find(i => touch.contains(route(i)) && !route.take(wakeAt).contains(route(i)))
              .getOrElse(route.size - 1)
            for (to <- way(route(from), meeting, shut); on <- way(meeting, route(next), shut)) {
              hold = Some(meeting)
              after = on ++ route.drop(next + 1)
              route = route.take(from + 1) ++ to ++ after
            }
          }
          val careful = Json.`object`(
            "sweep",
            Integer.valueOf(200),
            "scout",
            Integer.valueOf(1),
            "gap",
            Integer.valueOf(350),
            "standoff",
            Integer.valueOf(3)
          )
          for (h <- hold; b <- wakes.headOption; bait <- after.find(b.has)) {
            careful.set("hold", list(Vector(h._1, h._2)))
            careful.set("bait", list(Vector(bait._1, bait._2)))
            // Far from one another, and from where the horde and we shall pass
            var spread = Vector.empty[Place]
            val known  =
              route.take(Math.max(0, wakeAt - 12)).distinct.filter(place => after.forall(far(_, place) > 25))
            while (spread.size < 6 && spread.size < known.size)
              spread :+= known.maxBy(place =>
                (after.map(far(_, place)).min min 40.0) +
                  2 * (if (spread.isEmpty) 0.0 else spread.map(far(_, place)).min min 30.0)
              )
            if (spread.nonEmpty) careful.set("spread", list(spread))
          }
          val plan = Json.`object`(
            "auto",
            java.lang.Boolean.TRUE,
            "runners",
            list(ours.map(_.getType).filter(kind => kind.canAttack && !kind.isHero).map(_.toString).distinct),
            "route",
            list(route),
            "touch",
            list(touch),
            "rest",
            list(Vector.empty),
            "careful",
            careful,
            // Those who lie off the way have health 0: they are left alone
            "marks",
            list(sleepers.map(sleeper =>
              Vector[Any](
                sleeper(0),
                sleeper(1),
                sleeper(2),
                if (route.exists(far(_, (sleeper(0) / 32, sleeper(1) / 32)) < 14)) sleeper(3) else 0
              )
            ))
          )
          With.logger.debug(
            s"CAMPAIGN careful plan of its own: consoles $touch, hold $hold, careful $careful, " +
              s"route ${route.mkString(" ")}"
          )
          return Some(plan)
        case None =>
          // Which console is nearest, of those that open something still shut
          val next = consoles
            .filter(console => shut.contains(console._2))
            .map(_._1)
            .distinct
            .flatMap(console => way(at, console.middle, shut).map(w => (console, w)))
          if (next.isEmpty) {
            ok = false
            With.logger.debug(s"CAMPAIGN careful: no way from $at to $end with ${shut.size} doors shut")
          } else {
            val (console, there) = next.minBy(_._2.size)
            route ++= there
            touch :+= console.middle
            at = console.middle
            shut = shut.filterNot(door => consoles.exists(c => c._1 == console && c._2 == door))
          }
      }
      None
    })
  }
}
