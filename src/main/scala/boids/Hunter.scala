package boids

import cs214.{BoidSequence, Vector2, BoidNil, BoidCons}
import java.awt.Color

/**
 * Defines the basic settings and constants used by Hunter boids.
 * 
 * Hunters are the aggressive type in the simulation. They try to track down
 * other boids around them while keeping a bit of distance from each other.
 * If there’s no visible target, they simply keep moving and spread out naturally.
 */
object Hunters:
  val HUNTERS_TYPE: BoidType = BoidType.Hunter
  val HUNTERS_SIZE: Float = 1f
  val HUNTERS_COLOR: Color = Color.RED

  // Behavior knobs
  val STEER_WEIGHT: Float = 1.0f
  val SAME_HUNTER_AVOID_WEIGHT: Float = 0.8f
  val PREDICTION_MIN_TAU: Float = 0.1f
  val PREDICTION_MAX_TAU: Float = 1.5f
  val DESIRED_MIN_SPEED: Float = 3.0f
  val EPS: Float = 1e-3f


/**
 * A single Hunter boid.
 * 
 * Hunters behave like a regular Boid but with an extra "chase" instinct —
 * they lock on to nearby prey and steer toward them while still avoiding
 * other Hunters to prevent overlapping.
 *
 * @param position  starting position of the Hunter
 * @param velocity  initial velocity vector
 * @param boidType  defaults to Hunter type
 * @param size      display size of the Hunter
 * @param color     color used to draw the Hunter
 */
class Hunter(
    position: Vector2,
    velocity: Vector2,
    boidType: BoidType = Hunters.HUNTERS_TYPE,
    size: Float = Hunters.HUNTERS_SIZE,
    color: Color = Hunters.HUNTERS_COLOR
) extends Boid(position, velocity, boidType, size, color)


/**
 * Calculates the custom steering force that defines how a Hunter moves.
 *
 * Hunters mainly do two things:
 *  - chase the nearest non-Hunter boid (called prey)
 *  - keep a small gap between other Hunters
 * If there’s nothing around, they simply move forward.
 *
 * @param thisBoid the Hunter being updated
 * @param boidsWithinPerceptionRadius nearby boids inside the Hunter’s perception range
 * 
 * @return a Vector2 showing the final steering force applied on the Hunter
 *
 * @requires thisBoid.boidType == BoidType.Hunter
 * @ensures  result != null
 */
def huntersForce(thisBoid: Boid, boidsWithinPerceptionRadius: BoidSequence): cs214.Vector2 =
  // Separate neighbors into prey and fellow Hunters
  val neigh = boidsWithinPerceptionRadius.filter(b => b != thisBoid)
  if neigh.isEmpty then return Vector2.Zero

  val prey = neigh.filter(b => b.boidType != BoidType.Hunter)
  val fellows = neigh.filter(b => b.boidType == BoidType.Hunter)

  // Pick the closest prey if any exist
  val maybeTarget: Option[Boid] =
    if prey.isEmpty then None
    else Some(selectNearest(prey, thisBoid.position))

  // Predict where the target will be and steer toward it
  val pursuit: Vector2 = maybeTarget match
    case None => Vector2.Zero
    case Some(target) =>
      val relPos = target.position - thisBoid.position
      val dist = math.max(relPos.norm, Hunters.EPS).toFloat
      val vH = thisBoid.velocity.norm
      val closingSpeed = math.max(vH + 0.02f, Hunters.EPS)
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

  // Add a soft repulsion between other Hunters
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


/**
 * Chooses the nearest visible prey relative to the Hunter.
 *
 * @param prey a list of non-Hunter boids inside perception range
 * @param reference the Hunter’s position
 * 
 * @return the nearest prey Boid found in the sequence
 *
 * @requires prey.isEmpty == false
 * @ensures  result != null
 */
private def selectNearest(prey: BoidSequence, reference: Vector2): Boid =
  def isBetter(a: Boid, b: Boid): Boolean =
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
