package boids

import cs214.{BoidSequence, Vector2}
import java.awt.Color

/**
 * TO-DO:
    1) DO THE FORCE RECALCULATION DEPENDENT ON THE BOID WITHIN THE PERCEPTION RADIUS (IS IT PERCEPTION RADIUS, OR COULD IT BE SOMETHING ELSE? IDK)
    2) DEPENDING ON WHETHER THE HUNTER SEES THE BOID IN ITS RADIUS OR NOT, IT WILL EXPERIENCE AN ATTRACTION FORCE TOWARDS THE BOID AND THUS "HUNT DOWN" THE
    BOID WITHIN THE RADIUS
    3) IMPLEMENT ANYTHING ELSE YOU DEEM AS NECESSARY
 * 
*/

object Hunters:
    val HUNTERS_TYPE: BoidType = BoidType.Hunter
    val HUNTERS_SIZE: Float = 1f
    val HUNTERS_COLOR: Color = Color.RED

    //Behavioral knobs
    val STEER_WEIGHT: Float = 1.0f
    val SAME_HUNTER_AVOID_WEIGHT: Float = 0.6f
    val PREDICTION_MIN_TAU: Float = 0.1f
    val PREDICTION_MAX_TAU: Float = 1.5f
    val PREFER_GATHERERS: Boolean = true
    val DESIRED_MIN_SPEED: Float = 3.0f

class Hunter (
    position: Vector2,
    velocity: Vector2,
    boidType: BoidType = Hunters.HUNTERS_TYPE,
    size: Float = Hunters.HUNTERS_SIZE,
    color: Color = Hunters.HUNTERS_COLOR,
) extends Boid(position, velocity, boidType, size, color)

/** Hunter-specific force*/
def huntersForce(thisBoid: Boid, boidsWithinPerceptionRadius: BoidSequence): cs214.Vector2 =
  //Split neighborhood into prey vs fellow hunters
  val neigh = boidsWithinPerceptionRadius.filter(b => b != thisBoid)
  if neigh.isEmpty then return Vector2.Zero

  val prey = neigh.filter(b => b.boidType != BoidType.Hunter)
  val fellows = neigh.filter(b => b.boidType == BoidType.Hunter)

  //Choose target
  val maybeTarget =
    if prey.isEmpty then None
    else
      val sorted =
        if Hunters.PREFER_GATHERERS then
          prey.sortBy(b => (b.boidType != BoidType.Gatherer, (b.position - thisBoid.position).norm))
        else
          prey.sortBy(b => (b.position - thisBoid.position).norm)
      Some(sorted.head)

  //Pursuit steering with bounded prediction
  val pursuit: Vector2 = maybeTarget match
    case None => Vector2.Zero
    case Some(target) =>
      val relPos = target.position - thisBoid.position
      val dist = math.max(relPos.norm, Hunters.EPS).toFloat
      val vH = thisBoid.velocity.norm
      val vT = target.velocity.norm
      val closingSpeed = math.max(vH + 0.5f, Hunters.EPS) //Bias to keep tau reasonable even at equal speeds
      val tauRaw = dist / closingSpeed
      val tau = math.max(Hunters.PREDICTION_MIN_TAU, math.min(Hunters.PREDICTION_MAX_TAU, tauRaw)).toFloat

      val predicted = target.position + target.velocity * tau
      val toPred = predicted - thisBoid.position
      if toPred.norm <= Hunters.EPS then Vector2.Zero
      else
        val desiredSpeed = math.max(vH, Hunters.DESIRED_MIN_SPEED)
        val desired = toPred.normalized * desiredSpeed
        val steer = (desired - thisBoid.velocity) * Hunters.STEER_WEIGHT
        steer

  //Gentle spacing from other hunters
  val hunterAvoid: Vector2 =
    if fellows.isEmpty then Vector2.Zero
    else
      val contrib = fellows.mapVector2 { b =>
        val delta = thisBoid.position - b.position
        val d = math.max(delta.norm, Hunters.EPS).toFloat
        delta.normalized * (1.0f / d)
      }.sum
      contrib * Hunters.SAME_HUNTER_AVOID_WEIGHT

  pursuit + hunterAvoid

// Feel free anything else you feel is necessary for this class :)
