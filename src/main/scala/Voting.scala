package cents
/* Voting rule cellular automaton. 
 *
 * 2026 Anton Crombach, anton.crombach@inria.fr
 */

import java.awt.image.BufferedImage
import breeze.linalg._


class Voting(
    val x: Int = 512, 
    val y: Int = 512, 
    val radius: Int = 1, 
    val threshold: Int = 4
  ) extends LocalComputation(radius), Updatable, Imagable(x, y):
  
  // Default random number generator
  def rng = java.util.concurrent.ThreadLocalRandom.current()

  def initState(): Plane =
    // TODO invest in my own (fast) two-dimensional array class
    // Initialize the plane
    DenseMatrix.tabulate(x, y):
      case (i, j) => if rng.nextDouble(1.0) < 0.5 then 0 else 1

  def nextState(plane: Plane): Plane = 
    // TODO invest in my own (fast) two-dimensional array class
    // Go through plane, sum local nbh, wrapped boundary conditions
    DenseMatrix.tabulate(x, y): 
      case (i, j) => if sum(plane, i, j) < threshold then 0 else 1

  def planeToBufferedImage(plane: Plane, scale: Int = 1): BufferedImage =
    val canvas = new BufferedImage(plane.cols, plane.rows, BufferedImage.TYPE_BYTE_BINARY)
    val raster = canvas.getRaster
    xi.foreach: x =>
      yi.foreach: y =>
        raster.setSample(x, y, 0, plane(x, y))
    canvas

