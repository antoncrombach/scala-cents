package cents
/* Here i should write the simple voting rule cellular automaton. My trick will
 * be to write a few general functions for a CA and the rule will be specific.
 *
 * In the end I wonder how much I really need from Cash2.1... A few algorithms
 * (mostly Margolus/is diffusion) and a trick or two to set up boundaries and
 * neighborhoods, but that's all. The viewer is already done, a LazyList 
 */

import java.awt.Color
import java.awt.image.BufferedImage
import java.awt.image.WritableRaster
import breeze.linalg._


class Hypercycles(
    val x: Int = 512, 
    val y: Int = 512, 
    val radius: Int = 2
  ) extends LocalComputation(x, y, radius), SyncUpdate, Imagable(x, y):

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

  def randomNeighbour(plane: Plane, i: Int, j: Int): Int =
    val (ii, jj) = offsets(rng.nextInt(offsets.length))
    plane(wrap(i + ii, plane.cols), wrap(j + jj, plane.rows))

  def nextState(plane: Plane): Plane = 
    // Go through plane, pick random 
    DenseMatrix.tabulate(x, y):
      case (i, j) => 
        val u = rng.nextDouble(1.0)
        plane(i, j) match
          case EMPTY =>  
            val neighbor = randomNeighbour(plane, i, j)
            val catalyst = (neighbor % hyper.length) + 1
            if exists(plane, i, j, catalyst) || u < base_rate then neighbor else EMPTY
          case x => if u < death_rate then EMPTY else x

  // Output to image, screen or PNG file
  def planeToBufferedImage(plane: Plane, scale: Int=2):  BufferedImage =
    val canvas = new BufferedImage(plane.cols * scale, plane.rows * scale, BufferedImage.TYPE_INT_RGB)
    val raster = canvas.getRaster
    xi.foreach: i =>
      yi.foreach: j =>
        plane(i, j) match
          case EMPTY => setRectangle(raster, i*scale, j*scale, scale, scale, Color.black)
          case x => setRectangle(raster, i*scale, j*scale, scale, scale, hyper(x - 1))
    canvas

