package Tactic

import Information.Geography.Types.Base
import Lifecycle.With

object GetDefenseBase {
  /** On campaign maps the next site can be sixty tiles away: an army that waits there does not defend the workers at home. Not for
    * Protoss, whose plans are made for play without this. */
  private def near(base: Base, next: Base): Boolean = ! Campaign.Campaign.active || With.self.isProtoss || base.heart.center.pixelDistance(next.heart.center) < 32 * 30

  def apply(base: Base): Base = {
    base.natural.filter(b => b.isOurs || b.plannedExpoRecently && near(base, b)).getOrElse(base)
  }
}
