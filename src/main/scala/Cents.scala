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

// Using breeze because it supports two-dimensional matrices (array of array) 
// out of the box. Over time I should write my own Plane data object
import breeze.linalg._
type Plane = DenseMatrix[Int]

trait SyncUpdate:
  // Two methods that need to be implemented
  def initState(): Plane
  def nextState(plane: Plane): Plane

  // Lazy evaluation to generate new CA states (aka synchronous update)
  def moreStates(plane: Plane): LazyList[Plane] = 
    LazyList.iterate(plane)(nextState(_))


trait Neighbourhood(radius: Int):
  // Needs to be computed only once
  val offsets = for 
    i <- -radius to radius
    j <- -radius to radius
    if i != 0 || j != 0
  yield (i, j)


trait Imagable(x: Int, y: Int):
  // Vectors with indices 
  val xi = (0 until x).toVector
  val yi = (0 until y).toVector

  def setPixel(raster: WritableRaster, i: Int, j: Int, col: Color): Unit =
    val rgb = List(col.getRed(), col.getGreen(), col.getBlue())
    rgb.zipWithIndex.foreach: 
      case (color, band) => raster.setSample(i, j, band, color)

  def setRectangle(raster: WritableRaster, i: Int, j: Int, w: Int, h: Int, col: Color): Unit =
    val rgb = List(col.getRed(), col.getGreen(), col.getBlue())
    rgb.zipWithIndex.foreach: 
      case (color, band) => 
        val colors = Array.fill[Int](w*h)(color)
        raster.setSamples(i, j, w, h, band, colors)

  def planeToBufferedImage(plane: Plane, scale: Int = 1): BufferedImage


abstract class LocalComputation(x: Int, y: Int, radius: Int) extends Neighbourhood(radius):
  // Boundary wrap without modulo
  def wrap(i: Int, n: Int): Int =
    i match
      case x if x < 0  => x + n
      case x if x >= n => x - n
      case x           => x

  def sum(plane: Plane, i: Int, j: Int): Int =
    offsets.map: 
        case (ii, jj) => plane(wrap(i + ii, plane.cols), wrap(j + jj, plane.rows))
      .sum

  def exists(plane: Plane, i: Int, j: Int, target: Int): Boolean = 
    offsets.map:
        case (ii, jj) => plane(wrap(i + ii, plane.cols), wrap(j + jj, plane.rows))
      .contains(target)
  
  def fraction(plane: Plane, i: Int, j: Int, target: Int): Double =
    val c = offsets.map:
        case (ii, jj) => plane(wrap(i + ii, plane.cols), wrap(j + jj, plane.rows)) == target
      .count(_ == true)
    c / offsets.length.toDouble

