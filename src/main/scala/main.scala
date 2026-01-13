/*
 * 2026 Anton Crombach, anton.crombach@inria.fr
 */

import cents.CentsViewer
import cents.Voting
import cents.SpidersMosquitoes
import cents.Hypercycles

/* Why is the project called Cents?
 * 
 * Short answer: cents is a little bit of cash.
 * Long answer: CASH, aka Cellular Automata in Simulated Hardware, is an old 
 * C library that served the Theoretical Biology and Bioinformatics Group at
 * Utrecht University very well. I have taken a small part of the 
 * functionality from CASH to use here, and since a little bit of cash is a 
 * few cents, I called it "Cents". And, yes, that is a bad joke.
 */
@main 
def mytwocents(): Unit =
  // How big is the 2D grid?
  //val (x, y) = (1024, 1024)
  //val (x, y) = (512, 512)
  val (x, y) = (256, 256)
  //val (x, y) = (128, 128)

  // Create simulation that we want to run
  val sim = Voting(x, y)
  //val sim = SpidersMosquitoes(x, y)
  //val sim = Hypercycles(x, y)

  // Create centsviewer and go
  val is = sim.moreStates(sim.initState()).map(p => sim.planeToBufferedImage(p))
  CentsViewer(is)
