package Planning

import Information.Geography.Types.Base
import Lifecycle.With
import Mathematics.Points.Pixel
import ProxyBwapi.Buildable
import ProxyBwapi.UnitClasses.UnitClass
import Utilities.{?, Property}
import Utilities.Time.Seconds

class Blackboard {
  
  protected var resets: Vector[() => Unit] = Vector.empty
  protected def add[T](property: Property[T]): Property[T] = {
    resets = resets :+ (() => property.reset())
    property
  }
  
  def reset(): Unit = {
    resets.foreach(reset => reset())
  }

  val status                  : Property[Seq[String]]       = add(new Property(Seq.empty))
  val attackDestination       : Property[Option[Pixel]]     = add(new Property(None))
  val airlift                 : Property[Option[Campaign.Airlift]] = add(new Property(None))
  val pressOn                 : Property[Boolean]           = add(new Property(false))
  val run                     : Property[Option[Campaign.Run]] = add(new Property(None))
  val raid                    : Property[Option[Campaign.Raid]] = add(new Property(None))
  val siege                   : Property[Option[Campaign.Siege]] = add(new Property(None))
  val orders                  : Property[Seq[Campaign.StandingOrder]] = add(new Property(Seq.empty))
  val escorts                 : Property[Seq[Campaign.Escort]] = add(new Property(Seq.empty))
  val posts                   : Property[Seq[Campaign.Post]] = add(new Property(Seq.empty))
  val carry                   : Property[Option[Campaign.Carry]] = add(new Property(None))
  val masons                  : Property[Seq[ProxyBwapi.UnitInfo.FriendlyUnitInfo]] = add(new Property(Seq.empty))
  val fortress                : Property[Option[Campaign.Fortress]] = add(new Property(None))
  val fortressSaves           : Property[Boolean] = add(new Property(false))
  val garrison                : Property[Option[Mathematics.Points.Pixel]] = add(new Property(None))
  val aside                   : Property[Seq[ProxyBwapi.UnitInfo.FriendlyUnitInfo]] = add(new Property(Seq.empty))
  val ferry                   : Property[Option[Campaign.Ferry]] = add(new Property(None))
  val wings                   : Property[Seq[Campaign.Ferry]]   = add(new Property(Seq.empty))
  val aggressionRatio         : Property[Double]            = add(new Property(1.0))
  val wantToAttack            : Property[Boolean]           = add(new Property(false))
  val wantToHarass            : Property[Boolean]           = add(new Property(false))
  val scoutExpansions         : Property[Boolean]           = add(new Property(true))
  val ralph                   : Property[Boolean]           = add(new Property(true))
  val stealGas                : Property[Boolean]           = add(new Property(false))
  val droneWarfare            : Property[Boolean]           = add(new Property(false))
  val maximumScouts           : Property[Int]               = add(new Property(0))
  val gasWorkerFloor          : Property[Int]               = add(new Property(0))      // Require at least this many gas workers
  val gasWorkerCeiling        : Property[Int]               = add(new Property(200))    // Require no more than this many gas workers (unless saturated on minerals)
  val gasLimitFloor           : Property[Int]               = add(new Property(0))      // Max gas mining until at least this much gas
  val gasLimitCeiling         : Property[Int]               = add(new Property(500))    // Stop gas mining (if minerals are available) after this much gas
  val maxBuilderTravelFrames  : Property[Int]               = add(new Property(Seconds(50)()))
  val gasWorkerRatio          : Property[Double]            = add(new Property(?(With.self.isProtoss, 3.0 / 10.0, 3.0 / 8.0)))
  val crossScout              : Property[Boolean]           = add(new Property(false))
  val yoloing                 : Property[Boolean]           = add(new Property(false))
  val allowIslandBases        : Property[Boolean]           = add(new Property(false))
  val monitorBases            : Property[Boolean]           = add(new Property(false))
  val acePilots               : Property[Boolean]           = add(new Property(true))
  val darkTemplarSquad        : Property[Boolean]           = add(new Property(true))
  val makeDarkArchons         : Property[Boolean]           = add(new Property(false))
  val reaverDrop              : Property[Boolean]           = add(new Property(true))
  val reaverDropMaxReavers    : Property[Int]               = add(new Property(2))
  val reaverDropMultiShuttle  : Property[Boolean]           = add(new Property(false))
  val reaverDropContinuePressure: Property[Boolean]         = add(new Property(true))
  val maximumArchonEnergy     : Property[Int]               = add(new Property(50))
  val floatableBuildings      : Property[Vector[UnitClass]] = add(new Property(Vector.empty))
  val toCancel                : Property[Vector[Buildable]] = add(new Property(Vector.empty))
  /** Guard the first way out of the base, not the best choke within four zones, which may be half way to the enemy. */
  val guardNear               : Property[Boolean]           = add(new Property(false))
  val basesToHold             : Property[Vector[Base]]      = add(new Property(Vector.empty))
  val cannonRushBase          : Property[Option[Base]]      = add(new Property(None))
  val cannonRushMaximum: Property[Boolean] = add(new Property(false))
  val workerRushers           : Property[Int]               = add(new Property[Int](0))

  var lastStatus: Seq[String] = Seq.empty
}
