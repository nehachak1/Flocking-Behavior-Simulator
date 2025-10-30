package boids

import cs214.{BoidSequence, Vector2}
import java.awt.Color
import boids.Hordes.SPACING

/**
 * Defines the basic settings and constants used by Horde boids.
 *
 * Hordes aim to maintain a loose, v-shaped formation: they escape nearby
 * Hunters, keep gentle separation from fellow Hordes, nudge toward a
 * target spacing shell around neighbors, and align their headings.
 *
 * Constants:
 *  - HORDE_TYPE / SIZE / COLOR: Render + type metadata.
 *  - HORDE_SEPARATION_RADIUS: Minimum comfort radius for hard separation between Hordes.
 *  - SPACING: Preferred inter-boid spacing used by the cohesion “shape” term.
 *  - PHI: Preferred angle to the left/right of the forward direction.
 *  - DISTFACTOR: Controls how strongly distance from neighbors affects the force.
 *  - ANGFACTOR: Controls how strongly the angle relative to the forward direction affects the force.

 *  - EPS: Small epsilon to avoid division by zero.
 */
object Hordes:
    val HORDE_TYPE: BoidType = BoidType.Horde
    val HORDE_SIZE = 1f 
    val HORDE_COLOR: Color = Color.ORANGE 
    val HORDE_SEPARATION_RADIUS = 2f
    //used for horde shape
    val SPACING = 100f
    val PHI = 0.5f
    val DISTFACTOR = 10f
    val ANGFACTOR = 0.25f
    val EPS: Float = 1e-3f
/**
 * A single Horde boid.
 *
 * Hordes form a v-shape around neighbors, softly align velocity with nearby Hordes, repulse strongly if too
 * close, and steer away from Hunters within their avoidance radius.
 *
 * @param position  starting position
 * @param velocity  initial velocity
 * @param boidType  defaults to Horde type
 * @param size      display size
 * @param color     display color
 */
class Horde (
    position: Vector2,
    velocity: Vector2,
    boidType: BoidType = Hordes.HORDE_TYPE,
    size: Float = Hordes.HORDE_SIZE,
    color: Color = Hordes.HORDE_COLOR,
) extends Boid(position, velocity, boidType, size, color)
/**
 * Computes the Hunter avoidance force for a Horde boid.
 *
 * @param thisBoid                     the Horde being updated
 * @param boidsWithinAvoidanceRadius   neighbors considered for avoidance (all types)
 * @return a Vector2 repulsion sum away from nearby Hunters
 *
 * @requires thisBoid.boidType == BoidType.Horde
 * @ensures  result != null
 * @notes    Stable at very small distances via max(norm, EPS).
 */

def hordeSpecificForce(thisBoid: Boid, boidsWithinAvoidanceRadius: BoidSequence): cs214.Vector2 = {
    val huntersInRange = boidsWithinAvoidanceRadius.filter(b => b.boidType == BoidType.Hunter)
        
    huntersInRange.mapVector2(h => {
        val dist = thisBoid.position - h.position
        val distNorm = dist.norm
        val safeDivisionFactor = math.max(distNorm,Hordes.EPS)
        dist/(safeDivisionFactor*safeDivisionFactor)
        }).sum
}
/**
 * Computes a cohesion force that helps Hordes form their flowing, V shape using an exponential smoothing function.
 *
 * Each nearby Horde contributes a force that:
 *  - pulls slightly closer if too far from the ideal spacing,
 *  - pushes slightly away if too close,
 *  - prefers positions slightly to the left/right of the forward direction.
 *
 * @param thisBoid                     the Horde being updated
 * @param boidsWithinPerceptionRadius  nearby boids to consider
 * @return a Vector2 cohesion force
 */
def hordeCohesionForce(thisBoid : Boid, boidsWithinPerceptionRadius : BoidSequence) : Vector2 = 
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
/**
 * Keeps Hordes from getting too close to each other.
 *
 * If another Horde is inside HORDE_SEPARATION_RADIUS, apply a short-range push away; otherwise, no effect.
 *
 * @param thisBoid                    the Horde being updated
 * @param boidsWithinAvoidanceRadius  nearby boids considered for separation
 * @return a Vector2 pushing away from too-close Hordes (or Zero if none)
 * @requires thisBoid.boidType == BoidType.Horde
 */

def hordeAvoidanceForce(thisBoid : Boid, boidsWithinAvoidanceRadius : BoidSequence) : Vector2 = 
    {
        val hordeNeighbors = boidsWithinAvoidanceRadius.filter(b => (b.boidType == BoidType.Horde && b != thisBoid))
        if hordeNeighbors.isEmpty then Vector2.Zero
        else hordeNeighbors.mapVector2(b => {
        val distanceForSeparation = thisBoid.position.distanceTo(b.position)
        val divisionFactor =math.max(distanceForSeparation,Hordes.EPS)
        if distanceForSeparation > Hordes.HORDE_SEPARATION_RADIUS then Vector2.Zero else (thisBoid.position - b.position)/(divisionFactor*divisionFactor)
    }).sum
    }
/**
 * Aligns a Horde’s velocity with its nearby Hordes.
 *
 * Computes the average neighbor velocity and gently steers toward it.
 *
 * @param thisBoid                     the Horde being updated
 * @param boidsWithinPerceptionRadius  nearby boids considered for alignment
 * @return a Vector2 steering toward the neighbors’ average velocity (or Zero if none)
 * @requires thisBoid.boidType == BoidType.Horde
 */
def hordeAlignmentForce(thisBoid : Boid, boidsWithinPerceptionRadius : BoidSequence) : Vector2 = 
    val hordeNeighbors = boidsWithinPerceptionRadius.filter(b => (b.boidType == BoidType.Horde && b != thisBoid))  
    if hordeNeighbors.length == 0 then Vector2.Zero
        else {
            val avgVel =hordeNeighbors.mapVector2(b => b.velocity).sum / hordeNeighbors.length.toFloat
            avgVel - thisBoid.velocity} / 10f


