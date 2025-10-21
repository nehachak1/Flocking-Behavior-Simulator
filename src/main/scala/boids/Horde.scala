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

class Horde (
    position: Vector2,
    velocity: Vector2,
    boidType: BoidType = Hordes.HORDE_TYPE,
    size: Float = Hordes.HORDE_SIZE,
    color: Color = Hordes.HORDE_COLOR,
) extends Boid(position, velocity, boidType, size, color)

def hordesForce(thisBoid: Boid, boidsWithinAvoidanceRadius: BoidSequence): cs214.Vector2 = {
    cs214.Vector2() // TO-DO: Implement the forces for the horde
}

//Feel free anything else you feel is necessary for this class :)

