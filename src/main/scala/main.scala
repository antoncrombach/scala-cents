/*
 * Copyright Anton Crombach, anton.crombach@inria.fr
 */

import cents.CentsViewer
import cents.Voting
import cents.SpidersMosquitoes
import cents.Hypercycles


@main def mytwocents(): Unit =
  // How big is the 2D grid?
  //val (x, y) = (1024, 1024)
  //val (x, y) = (512, 512)
  val (x, y) = (256, 256)
  //val (x, y) = (128, 128)

  // Create simulation that we want to run
  //val sim = Voting(x, y, threshold=4)
  val sim = SpidersMosquitoes(x, y)
  //val sim = Hypercycles(x, y)

  // Create centsviewer and go
  val is = sim.moreStates(sim.initState()).map(p => sim.planeToBufferedImage(p))
  CentsViewer(is)
