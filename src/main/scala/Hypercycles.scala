package cents
/* Hypercycles in a spatial setting.
 *
 * 2026 Anton Crombach, anton.crombach@inria.fr
 */

import java.awt.Color
import java.awt.image.BufferedImage
import java.awt.image.WritableRaster
import breeze.linalg._

/* Hypercycles are a cycle of biomolecules, with each molecule enhancing (or 
 * making possible) the reproduction of the next molecule in the cycle.
 *
 * In a spatial setting, hypercycles with more than 3 molecules make spirals.
 */
class Hypercycles(
    val x: Int = 512, 
    val y: Int = 512, 
    val radius: Int = 2
  ) extends LocalComputation(radius), Updatable, Imagable(x, y):

  // Nr of biomolecules in the hypercycle
  val EMPTY: Int = 0
  val hyper = Seq(Color.red, Color.blue, Color.cyan, Color.magenta, 
    Color.darkGray, Color.yellow, Color.white, Color.green, 
    Color.orange, Color.pink, Color.lightGray)

  // Base rate 
  val base_rate: Double = 0.05
  // Degradation
  val death_rate: Double = 0.06

  // Default random number generator
  def rng = java.util.concurrent.ThreadLocalRandom.current()
    
  // Initialize the plane
  def initState(): Plane =
    // +1 for EMPTY
    DenseMatrix.tabulate(x, y):
      case (i, j) => rng.nextInt(hyper.length + 1)

  // Sync update; at each site, if empty see about reproduction, else death (with probability)
  def nextState(plane: Plane): Plane = 
    DenseMatrix.tabulate(x, y):
      case (i, j) => 
        val u = rng.nextDouble(1.0)
        plane(i, j) match
          case EMPTY =>  
            val neighbour = randomNeighbour(plane, i, j, rng)
            val catalyst = (neighbour % hyper.length) + 1
            if exists(plane, i, j, catalyst) || u < base_rate then neighbour else EMPTY
          case x => if u < death_rate then EMPTY else x

  // Output to image, screen or PNG file
  // xi and yi are defined in the Imagable trait
  def planeToBufferedImage(plane: Plane, scale: Int=2):  BufferedImage =
    val canvas = new BufferedImage(plane.cols * scale, plane.rows * scale, BufferedImage.TYPE_INT_RGB)
    val raster = canvas.getRaster
    xi.foreach: i =>
      yi.foreach: j =>
        plane(i, j) match
          case EMPTY => setRectangle(raster, i*scale, j*scale, scale, scale, Color.black)
          case x => setRectangle(raster, i*scale, j*scale, scale, scale, hyper(x - 1))
    canvas

