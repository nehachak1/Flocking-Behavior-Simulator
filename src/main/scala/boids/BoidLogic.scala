package boids
import cs214.{Vector2, BoidSequence}
def boidsWithinRadius(thisBoid: Boid, boids: BoidSequence, radius: Float): BoidSequence =
  boids.filter(x => (x.position - thisBoid.position).norm < radius && x != thisBoid)

/** The HOF to calculate the cohesion & alignment forces*/
def cohesionAlignmentAbstraction (positionOrVelocity: Boolean): (Boid, BoidSequence) => cs214.Vector2 = 
  def cohesionAlignment (thisBoid: Boid, boidsWithinXRadius: BoidSequence): cs214.Vector2 = 
    if boidsWithinXRadius.isEmpty then cs214.Vector2.Zero
    else boidsWithinXRadius.filter(b => b != thisBoid && (thisBoid.position - b.position).norm != 0)
    .mapVector2{b => {
      if positionOrVelocity then b.position - thisBoid.position
      else b.velocity - thisBoid.velocity
    }}.sum./(boidsWithinXRadius.length.toFloat)
  cohesionAlignment

/** Force pushing boids away from each other */
def avoidanceForce(thisBoid: Boid, boidsWithinAvoidanceRadius: BoidSequence): cs214.Vector2 =
  if boidsWithinAvoidanceRadius.isEmpty then cs214.Vector2.Zero
  else 
    
    boidsWithinAvoidanceRadius.filter(b => b != thisBoid && (thisBoid.position - b.position).norm != 0)
    .mapVector2(b => {
      val distance = (thisBoid.position - b.position).norm
      val magnitude = 1.0/distance
      val direction = (thisBoid.position - b.position).normalized 
      val force = new Vector2(direction.x*magnitude, direction.y*magnitude)
      force
    }).sum

/** Force pushing boids towards each other */
def cohesionForce(thisBoid: Boid, boidsWithinPerceptionRadius: BoidSequence): cs214.Vector2 =
  cohesionAlignmentAbstraction(true)(thisBoid, boidsWithinPerceptionRadius)

/** Force pushing boids to align with the direction of their neighbors */
def alignmentForce(thisBoid: Boid, boidsWithinPerceptionRadius: BoidSequence): cs214.Vector2 =
  cohesionAlignmentAbstraction(false)(thisBoid, boidsWithinPerceptionRadius) 

/** Force keeping boids within simulation bounds */
def containmentForce(thisBoid: Boid, limits: BoundingBox): cs214.Vector2 =
  var forceX = 0.0
  var forceY = 0.0

  if (thisBoid.position.x < limits.xmin) then forceX = 1.0
  else if (thisBoid.position.x > limits.xmax) then forceX = -1.0

  if (thisBoid.position.y < limits.ymin) then forceY = 1.0
  else if (thisBoid.position.y > limits.ymax) then forceY = -1.0

  new Vector2(forceX, forceY)

def totalForce(
    thisBoid: Boid,
    allBoids: BoidSequence,
    physics: Physics,
    resources: Seq[Resource] = Seq.empty
): Vector2 =
  val withinPerceptionRadius = boidsWithinRadius(thisBoid, allBoids, physics.perceptionRadius)
  val cohere = thisBoid.boidType match 
    case boids.BoidType.Horde => hordeCohesionForce(thisBoid, withinPerceptionRadius)
    case boids.BoidType.Gatherer => hordeCohesionForce(thisBoid, withinPerceptionRadius) 
    case boids.BoidType.Hunter => cohesionForce(thisBoid, withinPerceptionRadius)
  val align = thisBoid.boidType match 
    case boids.BoidType.Horde => hordeAlignmentForce(thisBoid,withinPerceptionRadius)
    case boids.BoidType.Gatherer => hordeAlignmentForce(thisBoid, withinPerceptionRadius) 
    case boids.BoidType.Hunter => alignmentForce(thisBoid, withinPerceptionRadius)
  val withinAvoidanceRadius = boidsWithinRadius(thisBoid, withinPerceptionRadius, physics.avoidanceRadius)
  val avoid = thisBoid.boidType match 
    case boids.BoidType.Horde => hordeAvoidanceForce(thisBoid, withinAvoidanceRadius)
    case boids.BoidType.Gatherer => hordeAvoidanceForce(thisBoid, withinPerceptionRadius) 
    case boids.BoidType.Hunter => avoidanceForce(thisBoid, withinAvoidanceRadius)

  val contain = containmentForce(thisBoid, physics.limits)

  val boidSpecificForce = thisBoid.boidType match
    case BoidType.Hunter => huntersForce(thisBoid, withinPerceptionRadius)
    case BoidType.Horde => hordeSpecificForce(thisBoid, withinAvoidanceRadius)
    case BoidType.Gatherer => gatherersForce(thisBoid, withinPerceptionRadius, withinAvoidanceRadius, resources)


  val totalForce = avoid * physics.avoidanceWeight +
  cohere * physics.cohesionWeight +
  align * physics.alignmentWeight +
  contain * physics.containmentWeight +
  boidSpecificForce
 
  totalForce

/** Returns the given boid, one tick later */
def tickBoid(
    thisBoid: Boid,
    allBoids: BoidSequence,
    physics: Physics,
    resources: Seq[Resource] = Seq.empty
): Boid =
  val acceleration = totalForce(thisBoid, allBoids, physics, resources)
  val newPosition = thisBoid.position + thisBoid.velocity
  val newVelocity = thisBoid.velocity + acceleration

  
  if newVelocity.norm > physics.maximumSpeed then
    val clampedVelocity = newVelocity.normalized * physics.maximumSpeed
    Boid(newPosition, clampedVelocity, thisBoid.boidType, thisBoid.size, thisBoid.color)
  else if newVelocity.norm < physics.minimumSpeed then
    val clampedVelocity = newVelocity.normalized * physics.minimumSpeed
    Boid(newPosition, clampedVelocity, thisBoid.boidType, thisBoid.size, thisBoid.color)
  else
    Boid(newPosition, newVelocity, thisBoid.boidType, thisBoid.size, thisBoid.color)

/** Returns all boids, one tick later */
def tickWorld(
    allBoids: BoidSequence,
    physics: Physics,
    resources: Seq[Resource] = Seq.empty
): BoidSequence =
  allBoids.mapBoid(x => tickBoid(x, allBoids, physics, resources))