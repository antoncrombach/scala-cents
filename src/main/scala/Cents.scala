package cents
/* Core library with all the traits, abstract classes, etc.
 *
 * Anton Crombach, anton.crombach@inria.fr
 */

import java.awt.Color
import java.awt.image.BufferedImage
import java.awt.image.WritableRaster

// Using breeze because it supports two-dimensional matrices (array of array) 
// out of the box. Over time I should write my own Plane data object
import breeze.linalg._
type Plane = DenseMatrix[Int]


/* Interface to transition from one state to the next */
trait Updatable:
  // Create the initial (starting) state of the plane
  def initState(): Plane
  // Compute the next state; could be sync, async, stochastic
  def nextState(plane: Plane): Plane

  // Lazy evaluation to generate a new plane
  def moreStates(plane: Plane): LazyList[Plane] = 
    LazyList.iterate(plane)(nextState(_))


/* Interface to define a generalized Moore neighbourhood */
trait Neighbourhood(radius: Int):
  val offsets = for 
    i <- -radius to radius
    j <- -radius to radius
    if i != 0 || j != 0
  yield (i, j)


/* Interface to add visualization capabilities */
trait Imagable(x: Int, y: Int):
  // Vectors with indices 
  val xi = (0 until x).toVector
  val yi = (0 until y).toVector

  // Set a single RGB pixel
  def setPixel(raster: WritableRaster, i: Int, j: Int, col: Color): Unit =
    val rgb = List(col.getRed(), col.getGreen(), col.getBlue())
    rgb.zipWithIndex.foreach: 
      case (color, band) => raster.setSample(i, j, band, color)

  // Set a (small) rectangle of RGB pixels
  def setRectangle(raster: WritableRaster, i: Int, j: Int, w: Int, h: Int, col: Color): Unit =
    val rgb = List(col.getRed(), col.getGreen(), col.getBlue())
    rgb.zipWithIndex.foreach: 
      case (color, band) => 
        val colors = Array.fill[Int](w*h)(color)
        raster.setSamples(i, j, w, h, band, colors)

  // Create an image of the plane
  def planeToBufferedImage(plane: Plane, scale: Int = 1): BufferedImage


/* Like a cellular automaton, the big plane is updated locally */
abstract class LocalComputation(radius: Int) extends Neighbourhood(radius):

  // Boundary wrap without modulo
  def wrap(i: Int, n: Int): Int =
    i match
      case x if x < 0  => x + n
      case x if x >= n => x - n
      case x           => x

  // Sum over the neighbourhood
  def sum(plane: Plane, i: Int, j: Int): Int =
    offsets.map: 
        case (ii, jj) => plane(wrap(i + ii, plane.cols), wrap(j + jj, plane.rows))
      .sum

  // Is a specific value present?
  def exists(plane: Plane, i: Int, j: Int, target: Int): Boolean = 
    offsets.map:
        case (ii, jj) => plane(wrap(i + ii, plane.cols), wrap(j + jj, plane.rows))
      .contains(target)
  
  // Fraction of neighbours with target value
  def fraction(plane: Plane, i: Int, j: Int, target: Int): Double =
    val c = offsets.map:
        case (ii, jj) => plane(wrap(i + ii, plane.cols), wrap(j + jj, plane.rows)) == target
      .count(_ == true)
    c / offsets.length.toDouble

  // Return a random neighbour
  def randomNeighbour(plane: Plane, i: Int, j: Int, tlr: java.util.concurrent.ThreadLocalRandom): Int =
    val (ii, jj) = offsets(tlr.nextInt(offsets.length))
    plane(wrap(i + ii, plane.cols), wrap(j + jj, plane.rows))

