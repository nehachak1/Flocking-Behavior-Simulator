package boids

import cs214.{BoidNil, BoidCons, BoidSequence, Vector2}
import scala.util.Random
import java.awt.Color

class World(val physics: Physics):

  var resources: Seq[Resource] = World.generateRandomResources(physics, 8)
  def tick(boids: BoidSequence): BoidSequence = tickWorld(boids, physics, resources)

object World:
  def createRandomBoid(physics: Physics): Boid =
    val x = Random.between(physics.limits.xmin.toFloat, physics.limits.xmax.toFloat)
    val y = Random.between(physics.limits.ymin.toFloat, physics.limits.ymax.toFloat)
    val initialPosition = Vector2(x, y)

    val initialRotation = Random.between(0f, 2 * Math.PI.toFloat)
    val initialSpeed = Random.between(physics.minimumSpeed, physics.maximumSpeed)
    val initialVelocity = Vector2.UnitUp.rotate(initialRotation) * initialSpeed

    val boidType = generateRandomBoidType(0 until 100)

    Boid(initialPosition, initialVelocity, boidType)
    

  def createRandom(numBoids: Int, physics: Physics): BoidSequence =
    (0 until numBoids).foldLeft[BoidSequence](BoidNil()) { (seq, _) =>
      BoidCons(createRandomBoid(physics), seq)
    }

  /*A method introduced to generate random resources*/
  def generateRandomResources(physics: Physics, num: Int): Seq[Resource] =
    (0 until num).map { _ =>
      val x = Random.between(physics.limits.xmin.toFloat, physics.limits.xmax.toFloat)
      val y = Random.between(physics.limits.ymin.toFloat, physics.limits.ymax.toFloat)
      Resource(Vector2(x, y))
    }

  /*A method introduced to assign a random repartitioning of boid types according to a fixed ratio*/
  def generateRandomBoidType(r: Range): BoidType = 
    val unit = Random.between(r.start, r.end)
    
    if unit <= 0.1*r.end then BoidType.Hunter
    else if unit >= 0.85*r.end then BoidType.Gatherer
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
