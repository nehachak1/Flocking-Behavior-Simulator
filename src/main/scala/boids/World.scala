package boids

import cs214.{BoidNil, BoidCons, BoidSequence, Vector2}
import scala.util.Random
import java.awt.Color

class World(val physics: Physics):
  var resources: Seq[Resource] = World.generateRandomResources(physics, 8)
  def tick(boids: BoidSequence): BoidSequence = tickWorld(boids, physics, resources)

object World:
  val gathererRatio = 0.85f
  val hunterRatio = 0.1f
  val lowBound = 0
  val highBound = 100

  def createRandomBoid(physics: Physics): Boid =
    val x = Random.between(physics.limits.xmin.toFloat, physics.limits.xmax.toFloat)
    val y = Random.between(physics.limits.ymin.toFloat, physics.limits.ymax.toFloat)
    val initialPosition = Vector2(x, y)

    val initialRotation = Random.between(0f, 2 * Math.PI.toFloat)
    val initialSpeed = Random.between(physics.minimumSpeed, physics.maximumSpeed)
    val initialVelocity = Vector2.UnitUp.rotate(initialRotation) * initialSpeed

    val boidType = generateRandomBoidType(lowBound until highBound)

    Boid(initialPosition, initialVelocity, boidType)
    

  def createRandom(numBoids: Int, physics: Physics): BoidSequence =
    (0 until numBoids).foldLeft[BoidSequence](BoidNil()) { (seq, _) =>
      BoidCons(createRandomBoid(physics), seq)
    }

  /**
 * Adds the randomly placed Resource objects in the world.
 *
 * @param physics                     the set of physical contstants of the world
 * @param num                         the number of resources to place in the world
 * @return a new Resource instance placed in position (x, y) through a Vector2 insance
 *
 * @requires num >= 0
 * @ensures  resources.length == num
 * @notes    Stable at very small distances via max(norm, EPS).
 */
  def generateRandomResources(physics: Physics, num: Int): Seq[Resource] =
    require(num >= 0, "Number of resources must be non-negative")
    (0 until num).map { _ =>
      val x = Random.between(physics.limits.xmin.toFloat, physics.limits.xmax.toFloat)
      val y = Random.between(physics.limits.ymin.toFloat, physics.limits.ymax.toFloat)
      Resource(Vector2(x, y))
    }.ensuring(resources => resources.length == num, "Must generate exactly num resources")

 /**
 * Randomly assigns the boid types depending on a fixed ratio.
 *
 * @param r  A range of values to generate a random number within
 * @return the boidType of the chosen boid
 *
 * @requires r.start < r.end
 */
  def generateRandomBoidType(r: Range): BoidType = 
    require(r.start < r.end, "Range must be non-empty")
    val unit = Random.between(r.start, r.end)
    
    if unit <= hunterRatio*r.end then BoidType.Hunter
    else if unit >= gathererRatio*r.end then BoidType.Gatherer
    else BoidType.Horde
    
case class BoundingBox(
    xmin: Int,
    xmax: Int,
    ymin: Int,
    ymax: Int
)

case class Physics(
    limits: BoundingBox,
    minimumSpeed: Float,
    maximumSpeed: Float,
    perceptionRadius: Float,
    avoidanceRadius: Float,
    avoidanceWeight: Float,
    cohesionWeight: Float,
    alignmentWeight: Float,
    containmentWeight: Float
)

object Physics:
  val defaultLimits = BoundingBox(
    xmin = -500,
    xmax = 500,
    ymin = -350,
    ymax = 350
  )
  val default = Physics(
    limits = defaultLimits,
    minimumSpeed = 1f,
    maximumSpeed = 8f,
    perceptionRadius = 80f,
    avoidanceRadius = 15f,
    avoidanceWeight = 1f,
    cohesionWeight = 0.001f,
    alignmentWeight = 0.027f,
    containmentWeight = 0.5f
  )
