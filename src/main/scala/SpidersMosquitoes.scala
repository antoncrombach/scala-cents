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


enum Site:
  case Empty, Mosquito, Spider


class SpidersMosquitoes(val x: Int = 512, val y: Int = 512):
  // Breeze is in maintenance mode, but works and seems to be the most popular
  // solution to 2D arrays 
  import breeze.linalg._
  type Plane = DenseMatrix[Int]

  // Define constants for the simulation
  val xi = (0 until x).toVector
  val yi = (0 until y).toVector

  // Moore neighborhood
  val offsets = for 
    i <- -1 to 1
    j <- -1 to 1
    if i != 0 || j != 0
  yield (i, j)
  
  // Default random number generator
  def rng = java.util.concurrent.ThreadLocalRandom.current()

  // Boundary wrap without modulo
  private def wrap(i: Int, n: Int): Int =
    i match
      case x if x < 0  => x + n
      case x if x >= n => x - n
      case x           => x

  def neighborsSum(plane: Plane, i: Int, j: Int, target: Site): Int =
    offsets.map:
        case (ii, jj) => plane(wrap(i + ii, plane.cols), wrap(j + jj, plane.rows)) == target.ordinal
      .count(_ == true)

  def nextState(plane: Plane): Plane = 
    // Go through plane, how many spiders and mosquitoes, wrapped boundary conditions
    DenseMatrix.tabulate(x, y):
      case (i, j) =>
        val fracM = neighborsSum(plane, i, j, Site.Mosquito) / offsets.length.toDouble
        val fracS = neighborsSum(plane, i, j, Site.Spider) / offsets.length.toDouble
        val u = rng.nextDouble()
        Site.fromOrdinal(plane(i, j)) match
          case Site.Empty if u < fracM                 => Site.Mosquito.ordinal
          case Site.Empty if u < fracM + fracS         => Site.Spider.ordinal
          case Site.Mosquito if fracS > 0.0 || u < 0.6 => Site.Empty.ordinal
          case Site.Spider if fracM == 0 || u < 0.1    => Site.Empty.ordinal
          case x => x.ordinal

  // Lazy evaluation to generate new CA states (aka synchronous update)
  def moreStates(plane: Plane): LazyList[Plane] = 
    LazyList.iterate(plane)(nextState(_))

  private def setRasterSampleColor(raster: WritableRaster, i: Int, j: Int, col: Color): Unit =
    val rgb = List(col.getRed(), col.getGreen(), col.getBlue())
    rgb.zipWithIndex.foreach: 
        case (color, band) => raster.setSample(i, j, band, color)

  // Output to image, screen or PNG file
  def planeToBufferedImage(plane: Plane):  BufferedImage =
    val canvas = new BufferedImage(plane.cols, plane.rows, BufferedImage.TYPE_INT_RGB)
    val raster = canvas.getRaster
    xi.foreach: i =>
      yi.foreach: j =>
        Site.fromOrdinal(plane(i, j)) match
          case Site.Empty    => setRasterSampleColor(raster, i, j, Color.black)
          case Site.Spider   => setRasterSampleColor(raster, i, j, Color.magenta)
          case Site.Mosquito => setRasterSampleColor(raster, i, j, Color.cyan)
    canvas

  // Initialize the plane
  def initPlane(): Plane =
    DenseMatrix.tabulate(x, y):
      case (i, j) => 
        rng.nextDouble(1.0) match
          case x if x < 0.05             => Site.Mosquito.ordinal 
          case x if x >= 0.05 && x < 0.1 => Site.Spider.ordinal
          case x                         => Site.Empty.ordinal

