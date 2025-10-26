package boids

import cs214.{BoidSequence, Vector2, BoidNil, BoidCons}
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
    val HUNTERS_SIZE: Float = 1f //TO-DO: Change the size of hunters, if necessary
    val HUNTERS_COLOR: Color = Color.RED //TO-DO: Change the colour of hunters, if necessary

    //Behavioral knobs
    val STEER_WEIGHT: Float = 1.0f
    val SAME_HUNTER_AVOID_WEIGHT: Float = 0.6f
    val PREDICTION_MIN_TAU: Float = 0.1f
    val PREDICTION_MAX_TAU: Float = 1.5f
    val PREFER_GATHERERS: Boolean = true
    val DESIRED_MIN_SPEED: Float = 3.0f
    val EPS: Float = 1e-3f //VALI: This value causes the very jittery movement of the hunters
    //val EPS: Float = 5.0f //VALI: This is the quick fix to the line above - works better, but there are still some jitters happening


class Hunter (
    position: Vector2,
    velocity: Vector2,
    boidType: BoidType = Hunters.HUNTERS_TYPE,
    size: Float = Hunters.HUNTERS_SIZE,
    color: Color = Hunters.HUNTERS_COLOR,
) extends Boid(position, velocity, boidType, size, color)

def huntersForce(thisBoid: Boid, boidsWithinPerceptionRadius: BoidSequence): cs214.Vector2 =
  //Split neighborhood into prey vs fellow hunters
  val neigh = boidsWithinPerceptionRadius.filter(b => b != thisBoid)
  if neigh.isEmpty then return Vector2.Zero

  val prey = neigh.filter(b => b.boidType != BoidType.Hunter)
  val fellows = neigh.filter(b => b.boidType == BoidType.Hunter)

  //Choose target
  val maybeTarget: Option[Boid] =
    if prey.isEmpty then None
    else Some(selectNearest(prey, thisBoid.position))

  //Pursuit steering with bounded prediction
  val pursuit: Vector2 = maybeTarget match
    case None => Vector2.Zero
    case Some(target) =>
      val relPos = target.position - thisBoid.position
      val dist = math.max(relPos.norm, Hunters.EPS).toFloat
      val vH = thisBoid.velocity.norm
      val closingSpeed = math.max(vH + 0.5f, Hunters.EPS)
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

//Helper function to select the nearest prey
private def selectNearest(prey: BoidSequence, reference: Vector2): Boid =
  def isBetter(a: Boid, b: Boid): Boolean =
    if Hunters.PREFER_GATHERERS && (a.boidType == BoidType.Gatherer && b.boidType != BoidType.Gatherer) then true
    else
      val da = (a.position - reference).norm
      val db = (b.position - reference).norm
      da < db

  @annotation.tailrec
  def loop(seq: BoidSequence, current: Boid): Boid =
    seq match
      case BoidNil() => current
      case BoidCons(head, tail) =>
        val better = if isBetter(head, current) then head else current
        loop(tail, better)

  prey match
    case BoidNil() => throw new NoSuchElementException("No prey found")
    case BoidCons(head, tail) => loop(tail, head)

//Feel free anything else you feel is necessary for this class :)
