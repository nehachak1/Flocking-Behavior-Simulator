package boids
import cs214.{Vector2, BoidSequence}

//NOTE: THIS IS MY (VALI'S) IMPLEMENTATION FOR TEMPORARY USE!
def boidsWithinRadius(thisBoid: Boid, boids: BoidSequence, radius: Float): BoidSequence =
  boids.filter(x => (x.position - thisBoid.position).norm < radius && x != thisBoid)
  //TO-DO: USE YIGIT'S/NEHA'S IMPLEMENTATION OF THIS

//NOTE: THIS IS MY (VALI'S) IMPLEMENTATION FOR TEMPORARY USE!
def cohesionAlignmentAbstraction (positionOrVelocity: Boolean): (Boid, BoidSequence) => cs214.Vector2 = 
  def coAlAb (thisBoid: Boid, boidsWithinXRadius: BoidSequence): cs214.Vector2 = 
    if boidsWithinXRadius.isEmpty then cs214.Vector2.Zero
    else boidsWithinXRadius.filter(b => b != thisBoid && (thisBoid.position - b.position).norm != 0)
    .mapVector2{b => {
      if positionOrVelocity then b.position - thisBoid.position
      else b.velocity - thisBoid.velocity
    }}.sum./(boidsWithinXRadius.length.toFloat)
  coAlAb
  //TO-DO: TO REMOVE ONCE YIGIT'S/NEHA'S IMPLEMENTATION IS USED

/** Force pushing boids away from each other */
//NOTE: THIS IS MY (VALI'S) IMPLEMENTATION FOR TEMPORARY USE!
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
  //TO-DO: USE YIGIT'S/NEHA'S IMPLEMENTATION OF THIS

/** Force pushing boids towards each other */
//NOTE: THIS IS MY (VALI'S) IMPLEMENTATION FOR TEMPORARY USE!
def cohesionForce(thisBoid: Boid, boidsWithinPerceptionRadius: BoidSequence): cs214.Vector2 =
  cohesionAlignmentAbstraction(true)(thisBoid, boidsWithinPerceptionRadius)
  //TO-DO: USE YIGIT'S/NEHA'S IMPLEMENTATION OF THIS

/** Force pushing boids to align with the direction of their neighbors */
//NOTE: THIS IS MY (VALI'S) IMPLEMENTATION FOR TEMPORARY USE!
def alignmentForce(thisBoid: Boid, boidsWithinPerceptionRadius: BoidSequence): cs214.Vector2 =
  cohesionAlignmentAbstraction(false)(thisBoid, boidsWithinPerceptionRadius) 
  //TO-DO: USE YIGIT'S/NEHA'S IMPLEMENTATION OF THIS

/** Force keeping boids within simulation bounds */
//NOTE: THIS IS MY (VALI'S) IMPLEMENTATION FOR TEMPORARY USE!
def containmentForce(thisBoid: Boid, limits: BoundingBox): cs214.Vector2 =
  var forceX = 0.0
  var forceY = 0.0

  if (thisBoid.position.x < limits.xmin) then forceX = 1.0
  else if (thisBoid.position.x > limits.xmax) then forceX = -1.0

  if (thisBoid.position.y < limits.ymin) then forceY = 1.0
  else if (thisBoid.position.y > limits.ymax) then forceY = -1.0

  new Vector2(forceX, forceY) 
  //TO-DO: USE YIGIT'S/NEHA'S IMPLEMENTATION OF THIS

def totalForce(thisBoid: Boid, allBoids: BoidSequence, physics: Physics): Vector2 =
  val withinPerceptionRadius = boidsWithinRadius(thisBoid, allBoids, physics.perceptionRadius)
  val cohere = cohesionForce(thisBoid, withinPerceptionRadius)
  val align = alignmentForce(thisBoid, withinPerceptionRadius)
  val withinAvoidanceRadius = boidsWithinRadius(thisBoid, withinPerceptionRadius, physics.avoidanceRadius)
  val avoid = avoidanceForce(thisBoid, withinAvoidanceRadius)
  val contain = containmentForce(thisBoid, physics.limits)
  val boidSpecificForce = thisBoid.boidType match
    case BoidType.Hunter => huntersForce(thisBoid, withinPerceptionRadius)
    case BoidType.Horde => hordesForce(thisBoid, withinAvoidanceRadius)
    case BoidType.Gatherer => gatherersForce(thisBoid, withinPerceptionRadius)
    
    
    val total =
      avoid * physics.avoidanceWeight +
      cohere * physics.cohesionWeight +
      align * physics.alignmentWeight +
      contain * physics.containmentWeight +
      boidSpecificForce
  total

/** Returns the given boid, one tick later */
//NOTE: THIS IS MY (VALI'S) IMPLEMENTATION FOR TEMPORARY USE!
def tickBoid(thisBoid: Boid, allBoids: BoidSequence, physics: Physics): Boid =
  val acceleration = totalForce(thisBoid, allBoids, physics)
  val newPosition = thisBoid.position + thisBoid.velocity
  val newVelocity = thisBoid.velocity + acceleration
  
  if newVelocity.norm > physics.maximumSpeed then
    val clampedVelocity = newVelocity.normalized * physics.maximumSpeed
    Boid(newPosition, clampedVelocity, thisBoid.boidType, thisBoid.size, thisBoid.color)
  else if newVelocity.norm < physics.minimumSpeed then 
    val clampedVelocity = newVelocity.normalized * physics.maximumSpeed
    Boid(newPosition, new Vector2((newVelocity.x/newVelocity.norm) * physics.minimumSpeed, (newVelocity.y/newVelocity.norm) * physics.minimumSpeed),  
    thisBoid.boidType, thisBoid.size, thisBoid.color)
  else 
    Boid(newPosition, newVelocity, thisBoid.boidType, thisBoid.size, thisBoid.color)
  //TO-DO: USE YIGIT'S/NEHA'S IMPLEMENTATION OF THIS

/** Returns all the given boids, one tick later */
def tickWorld(allBoids: BoidSequence, physics: Physics): BoidSequence =
  allBoids.mapBoid(x => tickBoid(x, allBoids, physics))
