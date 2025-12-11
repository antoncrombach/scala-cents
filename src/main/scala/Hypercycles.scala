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

class Hypercycles(val x: Int = 512, val y: Int = 512):
  // Breeze is in maintenance mode, but works and seems to be the most popular
  // solution to 2D arrays 
  import breeze.linalg._
  type Plane = DenseMatrix[Int]

  // Define constants for the simulation
  val xi = (0 until x).toVector
  val yi = (0 until y).toVector

  // Moore neighborhood
  val offsets = for {
    i <- -2 to 2
    j <- -2 to 2
    if i != 0 || j != 0
  } yield (i, j)
  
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

  // Boundary wrap without modulo
  private def wrap(i: Int, n: Int): Int =
    i match
      case x if x < 0 => x + n
      case x if x >= n => x - n
      case x => x

  def neighborExists(plane: Plane, i: Int, j: Int, neighbor: Int): Boolean =
    offsets.map:
        case (ii, jj) => plane(wrap(i + ii, plane.cols), wrap(j + jj, plane.rows))
      .contains(neighbor)

  def randomNeighbor(plane: Plane, i: Int, j: Int): Int =
    val (ii, jj) = offsets(rng.nextInt(offsets.length))
    plane(wrap(i + ii, plane.cols), wrap(j + jj, plane.rows))
    
  def nextState(plane: Plane): Plane = 
    // Go through plane, pick random 
    DenseMatrix.tabulate(x, y):
      case (i, j) => 
        val u = rng.nextDouble(1.0)
        plane(i, j) match
          case EMPTY =>  
            val neighbor = randomNeighbor(plane, i, j)
            val catalyst = (neighbor % hyper.length) + 1
            if neighborExists(plane, i, j, catalyst) || u < base_rate then neighbor else EMPTY
          case x => if u < death_rate then EMPTY else x

  // Lazy evaluation to generate new CA states (aka synchronous update)
  def moreStates(plane: Plane): LazyList[Plane] = 
    LazyList.iterate(plane)(nextState(_))

  private def setRasterSampleColor(raster: WritableRaster, i: Int, j: Int, col: Color): Unit =
    val rgb = List(col.getRed(), col.getGreen(), col.getBlue())
    rgb.zipWithIndex.foreach: 
      case (color, band) => raster.setSample(i, j, band, color)

  private def setRasterSamplesColor(raster: WritableRaster, i: Int, j: Int, w: Int, h: Int, col: Color): Unit =
    val rgb = List(col.getRed(), col.getGreen(), col.getBlue())
    rgb.zipWithIndex.foreach: 
      case (color, band) => 
        val colors = Array.fill[Int](w*h)(color)
        raster.setSamples(i, j, w, h, band, colors)

  // Output to image, screen or PNG file
  def planeToBufferedImage(plane: Plane, scale: Int=2):  BufferedImage =
    val canvas = new BufferedImage(plane.cols * scale, plane.rows * scale, BufferedImage.TYPE_INT_RGB)
    val raster = canvas.getRaster
    xi.foreach: i =>
      yi.foreach: j =>
        plane(i, j) match
          case EMPTY => setRasterSamplesColor(raster, i*scale, j*scale, scale, scale, Color.black)
          case x => setRasterSamplesColor(raster, i*scale, j*scale, scale, scale, hyper(x - 1))
    canvas

  // Initialize the plane
  def initPlane(): Plane =
    // +1 for EMPTY
    DenseMatrix.tabulate(x, y):
      case (i, j) => rng.nextInt(hyper.length + 1)

