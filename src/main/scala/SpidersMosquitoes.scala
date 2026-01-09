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


enum Site:
  case Empty, Mosquito, Spider


class SpidersMosquitoes(
    val x: Int = 512, 
    val y: Int = 512, 
    val radius: Int = 1
  ) extends LocalComputation(x, y, radius), SyncUpdate, Imagable(x, y):

  // Default random number generator
  def rng = java.util.concurrent.ThreadLocalRandom.current()

  // Initialize the plane
  def initState(): Plane =
    DenseMatrix.tabulate(x, y):
      case (i, j) => 
        rng.nextDouble(1.0) match
          case x if x < 0.05             => Site.Mosquito.ordinal 
          case x if x >= 0.05 && x < 0.1 => Site.Spider.ordinal
          case x                         => Site.Empty.ordinal

  def nextState(plane: Plane): Plane = 
    // Go through plane, how many spiders and mosquitoes, wrapped boundary conditions
    DenseMatrix.tabulate(x, y):
      case (i, j) =>
        val fracM = fraction(plane, i, j, Site.Mosquito.ordinal)
        val fracS = fraction(plane, i, j, Site.Spider.ordinal)
        val u = rng.nextDouble()
        Site.fromOrdinal(plane(i, j)) match
          case Site.Empty if u < fracM                 => Site.Mosquito.ordinal
          case Site.Empty if u < fracM + fracS         => Site.Spider.ordinal
          case Site.Mosquito if fracS > 0.0 || u < 0.6 => Site.Empty.ordinal
          case Site.Spider if fracM == 0 || u < 0.1    => Site.Empty.ordinal
          case x => x.ordinal

  // Output to image, screen or PNG file
  def planeToBufferedImage(plane: Plane, scale: Int = 1):  BufferedImage =
    val canvas = new BufferedImage(plane.cols, plane.rows, BufferedImage.TYPE_INT_RGB)
    val raster = canvas.getRaster
    xi.foreach: i =>
      yi.foreach: j =>
        Site.fromOrdinal(plane(i, j)) match
          case Site.Empty    => setPixel(raster, i, j, Color.black)
          case Site.Spider   => setPixel(raster, i, j, Color.magenta)
          case Site.Mosquito => setPixel(raster, i, j, Color.cyan)
    canvas

