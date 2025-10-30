package boids

import cs214.{BoidSequence, Vector2}
import java.awt.Color
import scala.util.Random

/**
 * Represents the configuration and constants specific to Gatherer boids.
 * 
 * A Gatherer seeks out `Resource` objects within a certain sense radius.
 * If a resource is detected, the gatherer moves toward it using an attraction force.
 * If hunters are nearby, it applies an avoidance force to escape them.
 * Otherwise, it behaves like normal flocking boids (alignment, cohesion, avoidance).
 */
object Gatherers:
  val GATHERERS_TYPE: BoidType = BoidType.Gatherer
  val GATHERERS_SIZE: Float = 1.0f
  val GATHERERS_COLOR: Color = Color.GREEN
  val RESOURCE_ATTRACTION_WEIGHT: Float = 2.5f
  val RESOURCE_SENSE_RADIUS: Float = 120f
  val EPS: Float = 1e-3f
  val HUNTER_AVOID_WEIGHT: Float = 1.5f
  val MILD_COHESION_WEIGHT: Float = 0.3f

/**
 * A Resource object that Gatherer boids are attracted to.
 * @param position The 2D vector position of the resource in the world.
 */
case class Resource(position: Vector2)


/**
 * Represents a Gatherer boid instance.
 * 
 * A specialized subclass of `Boid` that overrides the default logic
 * to include attraction toward resources and avoidance of Hunters.
 */
class Gatherer(
    position: Vector2,
    velocity: Vector2,
    boidType: BoidType = Gatherers.GATHERERS_TYPE,
    size: Float = Gatherers.GATHERERS_SIZE,
    color: Color = Gatherers.GATHERERS_COLOR
) extends Boid(position, velocity, boidType, size, color)


/**
 * Computes the total custom force acting on a Gatherer boid.
 *
 * @param thisBoid The Gatherer boid for which forces are being computed.
 * @param boidsWithinPerceptionRadius Other boids within the Gatherer's perception radius.
 * @param boidsWithinAvoidanceRadius Boids within avoidance range (used for Hunter avoidance).
 * @param resources The list of all visible resources in the world.
 *
 * @return A `Vector2` representing the net force to be applied on the Gatherer.
 *
 * @requires thisBoid.boidType == BoidType.Gatherer
 * @ensures  result != null
 * 
 */
def gatherersForce(
    thisBoid: Boid,
    boidsWithinPerceptionRadius: BoidSequence,
    boidsWithinAvoidanceRadius: BoidSequence,
    resources: Seq[Resource] = Seq.empty
): Vector2 = 

  val huntersInRange = boidsWithinAvoidanceRadius.filter(b => b.boidType == BoidType.Hunter)
  val hunterAvoidanceForce =
    huntersInRange
      .mapVector2 { h =>
        val dist = thisBoid.position - h.position
        val distNorm = dist.norm
        val safeDiv = math.max(distNorm, Gatherers.EPS)
        dist / (safeDiv * safeDiv)
      }
      .sum * Gatherers.HUNTER_AVOID_WEIGHT

  if resources.isEmpty then
    Vector2.Zero + hunterAvoidanceForce
  else
    val visibleResources = resources.filter { r =>
      (r.position - thisBoid.position).norm < Gatherers.RESOURCE_SENSE_RADIUS
    }
    if visibleResources.isEmpty then
      Vector2.Zero + hunterAvoidanceForce
    else
      val nearest = visibleResources.minBy(r => (r.position - thisBoid.position).norm)
      val distance = (nearest.position - thisBoid.position).norm
      val direction = (nearest.position - thisBoid.position).normalized
      val distanceFactor = 1.0f / math.max(distance, 1.0f).toFloat
      val scaledAttraction = direction * (Gatherers.RESOURCE_ATTRACTION_WEIGHT * distanceFactor)
      val mildCohesion = cohesionForce(thisBoid, boidsWithinPerceptionRadius) * Gatherers.MILD_COHESION_WEIGHT
      scaledAttraction + mildCohesion + hunterAvoidanceForce
