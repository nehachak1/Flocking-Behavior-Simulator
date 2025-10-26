package boids

import cs214.{BoidSequence, Vector2}
import java.awt.Color

/**
 * TO-DO:
    1) DO THE FORCE RECALCULATION DEPENDENT ON THE HUNTER WITHIN THE PERCEPTION RADIUS (IS IT PERCEPTION RADIUS, OR COULD IT BE SOMETHING ELSE? IDK)
    2) DEPENDING ON WHETHER THE MEMBER OF THE HORDE SEES THE HUNTER OR NOT, IT WILL EXPERIENCE AN REPULSIVE FORCE AWAY FROM THE HUNTER AND THUS WILL
    ACT ACCORDING TO THE HORDE PHYSICS WE SPOKE ABOUT
    3) IMPLEMENT ANYTHING ELSE YOU DEEM AS NECESSARY
 * 
*/

object Hordes:
    val HORDE_TYPE: BoidType = BoidType.Horde
    val HORDE_SIZE = 1f //TO-DO: Change the size of hordes, if necessary
    val HORDE_COLOR: Color = Color.ORANGE //TO-DO: Change the colour of hordes, if necessary
    val HORDE_SEPARATION_RADIUS = 2f
    //used for horde shape
    val SPACING = 20f
    val PHI = 0.5f
    val DISTFACTOR = 10f
    val ANGFACTOR = 0.25f
    val EPS: Float = 1e-3f //VALI: This value causes the very jittery movement of the hordes
    //val EPS: Float = 5.0f //VALI: This is the quick fix to the line above - works better, but there are still some jitters happening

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

    val separateFromOtherHordeBoids : Vector2 = 
        if hordeNeighbors.isEmpty then Vector2.Zero
        else hordeNeighbors.mapVector2(b => {
        val distanceForSeparation = thisBoid.position.distanceTo(b.position)
        val divisionFactor =math.max(distanceForSeparation,Hordes.EPS)
        if distanceForSeparation > Hordes.HORDE_SEPARATION_RADIUS then Vector2.Zero else (thisBoid.position - b.position)/(divisionFactor*divisionFactor)
    }).sum
    val alignWithHorde : Vector2 = 
        if hordeNeighbors.isEmpty then Vector2.Zero
        else {
            val avgVel =hordeNeighbors.mapVector2(b => b.velocity).sum / hordeNeighbors.length.toFloat
            avgVel - thisBoid.velocity}
    val cohesion : Vector2 = hordeNeighbors.mapVector2(b =>
        {
            val distVector = b.position - thisBoid.position
            val distNorm = distVector.norm
            val forwardDir = thisBoid.velocity.normalized
            val angle = forwardDir.angleTo(distVector)

            val distComponent = math.exp(-(distNorm-Hordes.SPACING)*(distNorm-Hordes.SPACING)/(2*Hordes.DISTFACTOR*Hordes.DISTFACTOR))
            val angComponent = math.max(
                math.exp(-(angle-Hordes.PHI)*(angle-Hordes.PHI)/(2*Hordes.ANGFACTOR*Hordes.ANGFACTOR)),
                math.exp(-(angle+Hordes.PHI)*(angle+Hordes.PHI)/(2*Hordes.ANGFACTOR*Hordes.ANGFACTOR))
            )
            val distAndAng = (distComponent*angComponent).toFloat
            distVector * distAndAng
        }).sum
    val escapeFromHunters : Vector2 = huntersInRange.mapVector2(h => {
        val dist = thisBoid.position - h.position
        val distNorm = dist.norm
        val safeDivisionFactor = math.max(distNorm,Hordes.EPS)
        dist/(safeDivisionFactor*safeDivisionFactor)
        }).sum

    separateFromOtherHordeBoids*1.5f + alignWithHorde + cohesion*2.0f + escapeFromHunters*2.0f
}

//Feel free anything else you feel is necessary for this class :)

