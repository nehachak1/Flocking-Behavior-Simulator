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
  val huntersType: BoidType = BoidType.Hunter
  val huntersSize: Float = 1f
  val huntersColor: Color = Color.RED

  // Behavior knobs
  val steerWeight: Float = 1.0f
  val sameHunterAvoidWeight: Float = 0.8f
  val predictionMinTau: Float = 0.1f
  val predictionMaxTau: Float = 1.5f
  val desiredMinSpeed: Float = 3.0f
  val eps: Float = 1e-3f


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
    boidType: BoidType = Hunters.huntersType,
    size: Float = Hunters.huntersSize,
    color: Color = Hunters.huntersColor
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
  require(thisBoid.boidType == BoidType.Hunter, "this boid type must be hunter")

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
      // local tunables for readability + tweakability
      val minEps: Float = Hunters.eps
      val speedBias: Float = 0.02f
      val minTau: Float = Hunters.predictionMinTau
      val maxTau: Float = Hunters.predictionMaxTau
      val desiredMinSpeed: Float = Hunters.desiredMinSpeed
      val steerWeight: Float = Hunters.steerWeight

      val relPos = target.position - thisBoid.position
      val dist = math.max(relPos.norm, minEps).toFloat
      val vH = thisBoid.velocity.norm
      val closingSpeed = math.max(vH + speedBias, minEps)
      val tauRaw = dist / closingSpeed
      val tauClamped = math.min(maxTau, math.max(minTau, tauRaw)).toFloat

      val predicted = target.position + target.velocity * tauClamped
      val toPred = predicted - thisBoid.position

      if toPred.norm <= minEps then Vector2.Zero
      else
        val desiredSpeed = math.max(vH, desiredMinSpeed)
        val desired = toPred.normalized * desiredSpeed
        val steer = (desired - thisBoid.velocity) * steerWeight
        steer

  // Add a soft repulsion between other Hunters
  val hunterAvoid: Vector2 =
    if fellows.isEmpty then Vector2.Zero
    else
      val minEps: Float = Hunters.eps
      val invDistScale: Float = 1.0f
      val sameHunterAvoidWeight: Float = Hunters.sameHunterAvoidWeight

      val contrib = fellows.mapVector2 { b =>
        val delta = thisBoid.position - b.position
        val d = math.max(delta.norm, minEps).toFloat
        delta.normalized * (invDistScale / d)
      }.sum
      contrib * sameHunterAvoidWeight

  pursuit + hunterAvoid


/**
 * Chooses the nearest visible prey relative to the Hunter.
 *
 * @param prey a list of non-Hunter boids inside perception range
 * @param reference the Hunter’s position
 * 
 * @return the nearest prey Boid found in the sequence
 *
 * @requires !prey.isEmpty
 * @ensures  result != null
 */
private def selectNearest(prey: BoidSequence, reference: Vector2): Boid =
  require(!prey.isEmpty, "list of prey must not be empty")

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
