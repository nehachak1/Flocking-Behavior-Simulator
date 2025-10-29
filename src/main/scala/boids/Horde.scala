package boids

import cs214.{BoidSequence, Vector2}
import java.awt.Color

object Hordes:
    val HORDE_TYPE: BoidType = BoidType.Horde
    val HORDE_SIZE = 1f
    val HORDE_COLOR: Color = Color.ORANGE
    //used for horde shape
    val EPS: Float = 5.0f

class Horde (
    position: Vector2,
    velocity: Vector2,
    boidType: BoidType = Hordes.HORDE_TYPE,
    size: Float = Hordes.HORDE_SIZE,
    color: Color = Hordes.HORDE_COLOR,
) extends Boid(position, velocity, boidType, size, color)

def hordesForce(thisBoid: Boid, boidsWithinAvoidanceRadius: BoidSequence): cs214.Vector2 = {
    val hordeNeighbors = boidsWithinAvoidanceRadius.filter(b => (b.boidType == BoidType.Horde && b != thisBoid))
    val huntersInRange = boidsWithinAvoidanceRadius.filter(b => b.boidType == BoidType.Hunter)

    val escapeFromHunters : Vector2 = huntersInRange.mapVector2(h => {
        val dist = thisBoid.position - h.position
        val distNorm = dist.norm
        val safeDivisionFactor = math.max(distNorm,Hordes.EPS)
        dist/(safeDivisionFactor*safeDivisionFactor)
        }).sum

    escapeFromHunters*2.0f
}


