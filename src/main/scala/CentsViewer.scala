package cents

import scala.swing._ 
import scala.swing.event._ 
import java.awt.{Graphics2D, Color} 
import java.awt.image.BufferedImage


/** CentsViewer, a simple GUI to look at spatially-extended simulations. 
 *
 * Code is inspired from various sources across the Internet. To get started in
 * Scala, I especially benefitted from a similar effort published at
 * github.com/darrenjw 
 *
 * Note that Swing is an old, mature GUI framework, superseded by JavaFX in
 * many ways. Yet, for the simple things I want to do, a first prototype in
 * Swing is just fine. Also, Swing is by default included in Scala, which saves
 * me a dependency.
 *
 * @constructor create a new GUI with a list of images to show.  @param
 * simulationImages the lazy list of images
 */
class CentsViewer(var simulationImages: LazyList[BufferedImage]):
  /** GUIs need a window to get started */
  def top: Frame = new MainFrame {
    
    // Why is the project called Cents?
    //
    // Cash2.1 is a C library for creating spatial simulations using discrete
    // grids, aka cellular automata. It has been in development and use for
    // several decades and has accumulated some tech debt. Here we start with a
    // clean slate in Scala to create a minimal library for prototyping spatial
    // simulations. There is no need to re-invent the wheel, though, and the
    // objective of Cents is to salvage some of the good practices of Cash.
    //
    // Code to save image as PNG
    // javax.imageio.ImageIO.write(panel.bi, "png", new java.io.File(f"image_$frameCounter%06d.png"))
    title = "Cents"

    // Window dimensions
    val (myX, myY) = (512, 512)
    // Resizing forbidden
    this.peer.setResizable(false)

    // World dimensions
    val (x, y) = (simulationImages.head.getWidth, simulationImages.head.getHeight)
    // Create panel to draw on and give it scrollbars (if needed)
    val panel = ImagePanel(x, y)
    val scrollview = new ScrollPane(panel):
      preferredSize = Swing.pair2Dimension(math.min(myX, x), math.min(myY, y))

    // Control panel with two buttons and an image counter
    val start = new Button: 
      text = "Play"
    val stop = new Button:
      text = "Stop"
    val count = new Label:
      text = "Image: 0"
      horizontalTextPosition = Alignment.Trailing

    // Make the control panel by putting the buttons and label together
    val buttons = new BorderPanel:
      add(new FlowPanel:
          contents += start
          contents += stop
          hGap = 3, 
        BorderPanel.Position.West)
      add(count, BorderPanel.Position.East)
      border = Swing.EmptyBorder(1, 2, 1, 2)
    
    // Putting world (image) and control panel together
    contents = new BoxPanel(Orientation.Vertical):
      contents += scrollview
      contents += buttons
      border = Swing.EmptyBorder(2, 2, 2, 2)

    // Track nr of shown images
    var imageCount: Long = 0
    // Frames Per Second. 60 fps = 16.667 ms
    val fps = (0.5 + (1000.0 / 60.0)).toInt
    // Each timestep we display a next image
    val timer = new javax.swing.Timer(fps, Swing.ActionListener(e => 
      // One more image shown
      imageCount += 1
      count.text = "Image: " + imageCount.toString
      // Advance to next image
      panel.bi = simulationImages.head
      simulationImages = simulationImages.tail
      // Put something new out in the world
      panel.repaint()
    ))

    // Event handling
    listenTo(start)
    listenTo(stop)
    listenTo(scrollview.mouse.clicks)
    listenTo(scrollview.mouse.moves)

    // Track mouse position for scrolling by mouse drag
    var lastDragPoint: Option[(Int, Int)] = None

    // React to buttons pushed etc.
    reactions += {
      // Simple simulation start/stop control
      case ButtonClicked(b) => 
        if b.text == "Play" then
          timer.start()
        else if b.text == "Stop" then
          timer.stop()

      // Code below is from ChatGPT, which for once gave a useful answer --- usually it does not
      case MouseDragged(_, point, modifiers) =>
        lastDragPoint match
          case Some((lastX, lastY)) =>
            val dx = lastX - point.x
            val dy = lastY - point.y
            scrollview.horizontalScrollBar.value = math.max(0, scrollview.horizontalScrollBar.value + dx)
            scrollview.verticalScrollBar.value = math.max(0, scrollview.verticalScrollBar.value + dy)
          // Only at the start of dragging is None a possible outcome, no code to execute though
          case None =>

        // Keep track of that last mouse position
        lastDragPoint = Some(point.x, point.y)

      // Dragging finished
      case MouseReleased(_, _, _, _, _) =>
        lastDragPoint = None
      // End of ChatGPT contribution
    }
  }

/** Factory to make a CentsViewer */
object CentsViewer:
  /** Creates GUI to view images
   *
   * @param simulationImages lazy list of images
   */
  def apply(simulationImages: LazyList[BufferedImage]): CentsViewer =
    val cv = new CentsViewer(simulationImages)
    // After creating the GUI in the constructor, make it visible on screen
    cv.top.visible = true
    cv

/** Panel to draw raster images on.
 *
 * Swing does not provide a canvas component, so we make one ourselves.
 */
case class ImagePanel(var bi: BufferedImage) extends Panel:
  override def paintComponent(g: Graphics2D) =
    // Set background to white
    g.setColor(Color.white)
    g.fillRect(0, 0, bi.getWidth, bi.getHeight)
    // Draw the image on top
    g.drawImage(bi, 0, 0, null)

/** Factory to make an ImagePanel */
object ImagePanel:
  /** Create buffer to hold image data, create ImagePanel.
   *
   * @param x width of image
   * @param y height of image
   */
  def apply(x: Int, y: Int) =
    val bi = new BufferedImage(x, y, BufferedImage.TYPE_INT_RGB)
    val ip = new ImagePanel(bi)
    ip.preferredSize = new Dimension(x, y)
    ip

