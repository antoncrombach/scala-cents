package cents
/* Here i should write the simple voting rule cellular automaton. My trick will
 * be to write a few general functions for a CA and the rule will be specific.
 *
 * In the end I wonder how much I really need from Cash2.1... A few algorithms
 * (mostly Margolus/is diffusion) and a trick or two to set up boundaries and
 * neighborhoods, but that's all. The viewer is already done, a LazyList 
 */

import java.awt.image.BufferedImage


class Voting(val x: Int = 512, val y: Int = 512, val threshold: Int = 4):
  // Breeze is in maintenance mode, but works and seems to be the most popular
  // solution to 2D arrays 
  import breeze.linalg._
  type Plane = DenseMatrix[Int]

  // Define constants for the simulation
  val xi = (0 until x).toVector
  val yi = (0 until y).toVector

  // Moore neighborhood
  val offsets = for {
    i <- -1 to 1
    j <- -1 to 1
    if i != 0 || j != 0
  } yield (i, j)
  
  // Default random number generator
  def rng = java.util.concurrent.ThreadLocalRandom.current()

  private def wrap(i: Int, n: Int): Int =
    i match
      case x if x < 0  => x + n
      case x if x >= n => x - n
      case x           => x

  def neighborsSum(plane: Plane, i: Int, j: Int): Int =
    offsets.map: 
        case (ii, jj) => plane(wrap(i + ii, plane.cols), wrap(j + jj, plane.rows))
      .sum

  def nextState(plane: Plane): Plane = 
    // Go through plane, sum local nbh, wrapped boundary conditions
    DenseMatrix.tabulate(x, y): 
      case (i, j) => if neighborsSum(plane, i, j) < threshold then 0 else 1

  def moreStates(plane: Plane): LazyList[Plane] = 
    LazyList.iterate(plane)(nextState(_))

  def planeToBufferedImage(plane: Plane): BufferedImage =
    val canvas = new BufferedImage(plane.cols, plane.rows, BufferedImage.TYPE_BYTE_BINARY)
    val raster = canvas.getRaster
    xi.foreach: x =>
      yi.foreach: y =>
        raster.setSample(x, y, 0, plane(x, y))
    canvas

  def initPlane(): Plane =
    // Initialize the plane
    DenseMatrix.tabulate(x, y):
      case (i, j) => if rng.nextDouble(1.0) < 0.7 then 0 else 1

