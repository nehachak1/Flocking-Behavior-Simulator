package boids

import cs214.{BoidSequence, Vector2}
import java.awt.Color

/**
 * TO-DO:
    1) DO THE FORCE RECALCULATION DEPENDENT ON THE RESOURCE WITHIN THE PERCEPTION RADIUS (IS IT PERCEPTION RADIUS, OR COULD IT BE SOMETHING ELSE? IDK)
    2) INTRODUCE A SEPARATE OBJECT CALLED RESOURCE, WHICH IS IDENTIFIED BY THE GATHERER BOID
    3) DEPENDING ON WHETHER THE GATHERER SEES THE RESOURCE OR NOT, IT WILL EXPERIENCE AN ATTRACTION FORCE TOWARDS THE RESOURCE AND THUS
    BREAK FROM THE PACK
 * 
*/

object Gatherers:
    val GATHERERS_TYPE: BoidType = BoidType.Gatherer
    val GATHERERS_SIZE: Float = 1f //TO-DO: Change the size of hunters, if necessary
    val GATHERERS_COLOR: Color = Color.BLUE //TO-DO: Change the colour of gatherers, if necessary

class Gatherer (
    position: Vector2,
    velocity: Vector2,
    boidType: BoidType = Gatherers.GATHERERS_TYPE,
    size: Float = Gatherers.GATHERERS_SIZE,
    color: Color = Gatherers.GATHERERS_COLOR,
) extends Boid(position, velocity, boidType, size, color)

def gatherersForce(thisBoid: Boid, boidsWithinPerceptionRadius: BoidSequence): cs214.Vector2 = {
    cs214.Vector2() // TO-DO: Implement the forces for the hunters (might have to change the parameters depending on what we need for its calculation)
}

//Feel free anything else you feel is necessary for this class :)



