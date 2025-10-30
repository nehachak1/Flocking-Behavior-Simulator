package boids

import cs214.{BoidSequence, Vector2}
import java.awt.Color
import scala.util.Random

/**
 * A Gatherer is a Boid subtype that seeks out Resource objects.
 * When it perceives a Resource within its perception radius, it will experience
 * an attraction force towards that Resource (breaking from the pack).
 * Otherwise, it follows regular boid logic (alignment, cohesion, avoidance).
 */

object Gatherers:
  val GATHERERS_TYPE: BoidType = BoidType.Gatherer
  val GATHERERS_SIZE: Float = 1.0f
  val GATHERERS_COLOR: Color = Color.GREEN
  val RESOURCE_ATTRACTION_WEIGHT: Float = 2.5f
  val RESOURCE_SENSE_RADIUS: Float = 120f
  val EPS: Float = 1e-3f
  val HUNTER_AVOID_WEIGHT = 1.5f
  val MILD_COHESION_WEIGHT = 0.3f

case class Resource(position: Vector2)

/** A Gatherer boid class that overrides Boid behavior logic */
class Gatherer(
    position: Vector2,
    velocity: Vector2,
    boidType: BoidType = Gatherers.GATHERERS_TYPE,
    size: Float = Gatherers.GATHERERS_SIZE,
    color: Color = Gatherers.GATHERERS_COLOR
) extends Boid(position, velocity, boidType, size, color)

/**
 * Calculates the custom force for Gatherer boids.
 * - If resources are visible within the perception radius, apply attraction toward them.
 * - Otherwise, returns zero vector.
 */
def gatherersForce(
    thisBoid: Boid,
    boidsWithinPerceptionRadius: BoidSequence,
    boidsWithinAvoidanceRadius: BoidSequence,
    resources: Seq[Resource] = Seq.empty
): Vector2 = 
  val huntersInRange = boidsWithinAvoidanceRadius.filter(b => b.boidType == BoidType.Hunter)


  val hunterAvoidanceForce = huntersInRange.mapVector2(h => {
        val dist = thisBoid.position - h.position
        val distNorm = dist.norm
        val safeDivisionFactor = math.max(distNorm,Hordes.EPS)
        dist/(safeDivisionFactor*safeDivisionFactor)
        }).sum*Gatherers.HUNTER_AVOID_WEIGHT

  if resources.isEmpty then
    Vector2.Zero + hunterAvoidanceForce
  else
    // Gather all resources within sense radius
    val visibleResources = resources.filter { r =>
      (r.position - thisBoid.position).norm < Gatherers.RESOURCE_SENSE_RADIUS
    }

    if visibleResources.isEmpty then
      Vector2.Zero + hunterAvoidanceForce
    else
      // Computes the attraction to the "closest" resource, scaled by distance
      val nearest = visibleResources.minBy(r => (r.position - thisBoid.position).norm)
      val distance = (nearest.position - thisBoid.position).norm
      val direction = (nearest.position - thisBoid.position).normalized

      // The closer the resource, the stronger the pull (inverse square formula)
      val distanceFactor = 1.0f / math.max(distance, 1.0f).toFloat
      val scaledAttraction = direction * (Gatherers.RESOURCE_ATTRACTION_WEIGHT * distanceFactor)

      // Gatherers still have a "flocking" influence even when focused on resources
      val mildCohesion = cohesionForce(thisBoid, boidsWithinPerceptionRadius) * Gatherers.MILD_COHESION_WEIGHT

      scaledAttraction + mildCohesion + hunterAvoidanceForce

