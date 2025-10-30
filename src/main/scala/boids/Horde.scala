package boids

import cs214.{BoidSequence, Vector2}
import java.awt.Color
import boids.Hordes.SPACING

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
    val SPACING = 100f
    val PHI = 0.5f
    val DISTFACTOR = 10f
    val ANGFACTOR = 0.25f
    val EPS: Float = 1e-3f

class Horde (
    position: Vector2,
    velocity: Vector2,
    boidType: BoidType = Hordes.HORDE_TYPE,
    size: Float = Hordes.HORDE_SIZE,
    color: Color = Hordes.HORDE_COLOR,
) extends Boid(position, velocity, boidType, size, color)

def hordeSpecificForce(thisBoid: Boid, boidsWithinAvoidanceRadius: BoidSequence): cs214.Vector2 = {
    val huntersInRange = boidsWithinAvoidanceRadius.filter(b => b.boidType == BoidType.Hunter)
        
    huntersInRange.mapVector2(h => {
        val dist = thisBoid.position - h.position
        val distNorm = dist.norm
        val safeDivisionFactor = math.max(distNorm,Hordes.EPS)
        dist/(safeDivisionFactor*safeDivisionFactor)
        }).sum
}
def hordeCohesionForce(thisBoid : Boid,boidsWithinPerceptionRadius : BoidSequence) : Vector2 = 
    {
        val hordeNeighbors = boidsWithinPerceptionRadius.filter(b => (b.boidType == BoidType.Horde && b != thisBoid))
        hordeNeighbors.mapVector2(b =>
        {
            val distVector = b.position - thisBoid.position
            val distNorm = distVector.norm
            if distNorm == SPACING then Vector2.Zero
            else{
            val forwardDir = thisBoid.velocity.normalized
            val angle = forwardDir.angleTo(distVector)
            val correctedAngle = if angle.isNaN then 0 else angle
            val distComponent = math.exp(-(distNorm-Hordes.SPACING)*(distNorm-Hordes.SPACING)/(2*Hordes.DISTFACTOR*Hordes.DISTFACTOR))
            val angComponent = math.max(
                math.exp(-(correctedAngle-Hordes.PHI)*(correctedAngle-Hordes.PHI)/(2*Hordes.ANGFACTOR*Hordes.ANGFACTOR)),
                math.exp(-(correctedAngle+Hordes.PHI)*(correctedAngle+Hordes.PHI)/(2*Hordes.ANGFACTOR*Hordes.ANGFACTOR))
            )
            val distAndAng = (distComponent*angComponent).toFloat
            val inOutMultiplier = if distNorm > SPACING then -1 else 1
            distVector * distAndAng * inOutMultiplier.toFloat
        }}).sum *0.1f
    }
def hordeAvoidanceForce(thisBoid : Boid,boidsWithinPerceptionRadius : BoidSequence) : Vector2 = 
    {
        val hordeNeighbors = boidsWithinPerceptionRadius.filter(b => (b.boidType == BoidType.Horde && b != thisBoid))
        if hordeNeighbors.isEmpty then Vector2.Zero
        else hordeNeighbors.mapVector2(b => {
        val distanceForSeparation = thisBoid.position.distanceTo(b.position)
        val divisionFactor =math.max(distanceForSeparation,Hordes.EPS)
        if distanceForSeparation > Hordes.HORDE_SEPARATION_RADIUS then Vector2.Zero else (thisBoid.position - b.position)/(divisionFactor*divisionFactor)
    }).sum
    }
def hordeAlignmentForce(thisBoid : Boid,boidsWithinPerceptionRadius : BoidSequence) : Vector2 = 
    val hordeNeighbors = boidsWithinPerceptionRadius.filter(b => (b.boidType == BoidType.Horde && b != thisBoid))  
    if hordeNeighbors.length == 0 then Vector2.Zero
        else {
            val avgVel =hordeNeighbors.mapVector2(b => b.velocity).sum / hordeNeighbors.length.toFloat
            avgVel - thisBoid.velocity} / 10f


//Feel free anything else you feel is necessary for this class :)

