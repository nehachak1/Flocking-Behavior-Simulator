package boids

import cs214.{BoidSequence, Vector2}
import java.awt.Color

/*An enumeration of the BoidTypes that are present in the simulation*/
enum BoidType:
    case Hunter 
    case Horde 
    case Gatherer

case class Boid(
    position: Vector2,
    velocity: Vector2,
    boidType: BoidType,
    size: Float,
    color: Color
)

/*Applies the visual changes specific to the type of the boid*/
object Boid:
  def apply(position: Vector2, velocity: Vector2, boidType: BoidType): Boid = 
    val (size, color) = boidType match
      case BoidType.Hunter => (Hunters.HUNTERS_SIZE, Hunters.HUNTERS_COLOR)
      case BoidType.Horde => (Hordes.HORDE_SIZE, Hordes.HORDE_COLOR)
      case BoidType.Gatherer => (Gatherers.GATHERERS_SIZE, Gatherers.GATHERERS_COLOR)
    new Boid(position, velocity, boidType, size = size, color = color)
    