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
    val HUNTERS_SIZE: Float = 1f //TO-DO: Change the size of hunters, if necessary
    //val HUNTERS_COLOR: Color = Color.BLUE //TO-DO: Change the colour of hunters, if necessary
    val HUNTERS_COLOR: Color = Color.RED

class Hunter (
    position: Vector2,
    velocity: Vector2,
    boidType: BoidType = Hunters.HUNTERS_TYPE,
    size: Float = Hunters.HUNTERS_SIZE,
    color: Color = Hunters.HUNTERS_COLOR,
) extends Boid(position, velocity, boidType, size, color)

def huntersForce(thisBoid: Boid, boidsWithinPerceptionRadius: BoidSequence): cs214.Vector2 = {
    cs214.Vector2() // TO-DO: Implement the forces for the hunters (might have to change the parameters depending on what we need for its calculation)
}

//Feel free anything else you feel is necessary for this class :)
