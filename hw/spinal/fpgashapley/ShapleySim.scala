package fpgashapley

import spinal.core._
import spinal.core.sim._
import spinal.core
import Shapley._

object ExactShapleySim extends App {
  val nFeatures = 10;
  Config.sim.compile(ExactShapley(nFeatures)).doSim { dut =>
    // Fork a process to generate the reset and the clock on the dut
    dut.clockDomain.forkStimulus(period = 10)

    // Wait for reset to complete
    dut.clockDomain.waitRisingEdge()
    
    // Set up test inputs
    println("Setting up test inputs...")
    
    val inputValues = Seq(100, 50, 30, 70, 20, 0, 60, 80, 90, 10, 40)
    for (i <- 0 until nFeatures) {
      dut.io.input_values(i) #= inputValues(i % inputValues.length)
    }
    //dut.io.input_values(0) #= 100
    //dut.io.input_values(1) #= 50
    //dut.io.input_values(2) #= 30
    //dut.io.input_values(3) #= 70
    
    // Background values (baseline): [0, 0, 0, 0, ...]
    for (i <- 0 until nFeatures) {
      dut.io.background(i) #= 0
    }
    
    dut.clockDomain.waitRisingEdge()

    println(s"Input values: [${(0 until nFeatures).map(i => dut.io.input_values(i).toInt).mkString(", ")}]")
    println(s"Background values: [${(0 until nFeatures).map(i => dut.io.background(i).toInt).mkString(", ")}]")

    var cycles = 0
    println(s"Cycle $cycles: State=${dut.io.state.toInt}, featureIdx=${dut.io.featureIdx.toInt}, subsetIdx=${dut.io.subsetIdx.toInt}, ShapFreqState=${dut.io.ShapFreqState.toInt}, binCofstate=${dut.io.binCofstate.toInt}")
    // Start computation
    dut.io.start #= true
    dut.clockDomain.waitRisingEdge()
    dut.io.start #= false
    // Wait for computation to complete
    while ((!dut.io.done.toBoolean) && (cycles < 100000)) {
      cycles += 1
      println(s"Cycle $cycles: State=${dut.io.state.toInt}, featureIdx=${dut.io.featureIdx.toInt}, subsetIdx=${dut.io.subsetIdx.toInt}, ShapFreqState=${dut.io.ShapFreqState.toInt}, binCofstate=${dut.io.binCofstate.toInt}")
      dut.clockDomain.waitRisingEdge()
    }
    
    // Read final results
    // val shapleyValues = Array(
    //  dut.io.output(0).toInt,
    //  dut.io.output(1).toInt,
    //  dut.io.output(2).toInt,
    //  dut.io.output(3).toInt
    //)
    val shapleyValues = (0 until nFeatures).map(i => dut.io.output(i).toInt).toArray

    println(s"\nSimulation completed after $cycles cycles")
    println(s"Final Shapley values: [${shapleyValues.mkString(", ")}]")
    
    // Basic sanity checks
    val inputSum = (0 until nFeatures).map(i => dut.io.input_values(i).toInt).sum // Sum of input values
    val backgroundSum = (0 until nFeatures).map(i => dut.io.background(i).toInt).sum // Sum of background values
    val expectedTotalContribution = inputSum - backgroundSum
    val actualTotalContribution = shapleyValues.sum
    
    println(s"Expected total contribution: $expectedTotalContribution")
    println(s"Actual total contribution: $actualTotalContribution")
    
    // The sum of Shapley values should equal the difference between
    // the prediction with all features and the prediction with no features
    val tolerance = 2 // Allow some tolerance due to integer arithmetic
    if (Math.abs(actualTotalContribution - expectedTotalContribution) <= tolerance) {
      println("✓ Test PASSED: Sum of Shapley values matches expected total contribution")
    } else {
      println("✗ Test FAILED: Sum of Shapley values does not match expected contribution")
    }
    
    // Check that higher input values generally get higher Shapley values
    // (this is a heuristic check for this simple linear model)
    println("\nInput vs Shapley value comparison:")
    for (i <- 0 until nFeatures) {
      println(s"Feature $i: Input=${dut.io.input_values(i).toInt}, Shapley=${shapleyValues(i)}")
    }
    
    println("\nSimulation completed successfully!")
  }
}

object PredSim extends App {
  Config.sim.compile(MakePrediction(4)).doSim { dut =>
    // Fork a process to generate the reset and the clock on the dut
    dut.clockDomain.forkStimulus(period = 10)

    // Wait for reset to complete
    dut.clockDomain.waitRisingEdge()
    
    // Set up test inputs
    println("Setting up test inputs...")

    // Example input values: [10, 5, 3, 7]
    dut.io.input(0) #= 10
    dut.io.input(1) #= 5
    dut.io.input(2) #= 3
    dut.io.input(3) #= 7

    // Wait for a few clock cycles to let inputs settle
    dut.clockDomain.waitRisingEdge(5)

    // Read prediction result
    val prediction = dut.io.output.toInt
    println(s"Prediction output: $prediction")
    // For a simple linear model, the prediction should be the sum of inputs
    val expectedPrediction = 10 + 5 + 3 + 7 // is 25
    if (prediction == expectedPrediction) {
      println("✓ Test PASSED: Prediction matches expected value")
    } else {
      println("✗ Test FAILED: Prediction does not match expected value")
    }
  }
}

object MaskerSim extends App {
  Config.sim.compile(InputMasker(4)).doSim { dut =>
    // Fork a process to generate the reset and the clock on the dut
    dut.clockDomain.forkStimulus(period = 10)

    // Wait for reset to complete
    dut.clockDomain.waitRisingEdge()
    
    // Set up test inputs
    println("Setting up test inputs...")

    // Example input values: [10, 5, 3, 7]
    dut.io.input(0) #= 10
    dut.io.input(1) #= 5
    dut.io.input(2) #= 3
    dut.io.input(3) #= 7

    // Example mask: [true, false, true, false]
    dut.io.mask(0) #= true
    dut.io.mask(1) #= false
    dut.io.mask(2) #= true
    dut.io.mask(3) #= false

    dut.io.background(0) #= 42
    dut.io.background(1) #= 41
    dut.io.background(2) #= 40
    dut.io.background(3) #= 39

    // Wait for a few clock cycles to let inputs settle
    dut.clockDomain.waitRisingEdge(5)

    // Read masked output
    val maskedOutput = Array(
      dut.io.output(0).toInt,
      dut.io.output(1).toInt,
      dut.io.output(2).toInt,
      dut.io.output(3).toInt
    )
    
    println(s"Masked output: [${maskedOutput.mkString(", ")}]")
    val expectedOutput = Array(10, 41, 3, 39)
    if (maskedOutput.sameElements(expectedOutput)) {
      println("✓ Test PASSED: Masked output matches expected values")
    } else {
      println("✗ Test FAILED: Masked output does not match expected values")
    }
  }
}

object BinomSim extends App {
  Config.sim.compile(BinomialCoefficient(8, 8, 16)).doSim { dut =>
    // Fork a process to generate the reset and the clock on the dut
    dut.clockDomain.forkStimulus(period = 10)

    // Wait for reset to complete
    dut.clockDomain.waitRisingEdge()
    
    // Set up test inputs
    println("Setting up test inputs...")

    // Example inputs: n = 5, k = 2
    dut.io.n #= 5
    dut.io.k #= 2

    var cycles = 0

    println(s"Cycle $cycles: Current state = ${dut.io.state.toInt}, i = ${dut.io.i.toInt}, nReg = ${dut.io.nReg.toInt}, kReg = ${dut.io.kReg.toInt}")

    // Start computation
    dut.io.start #= true
    dut.clockDomain.waitRisingEdge()
    dut.io.start #= false

    // Wait for computation to complete
    while (!dut.io.done.toBoolean) {
      cycles += 1
      println(s"Cycle $cycles: Current state = ${dut.io.state.toInt}, i = ${dut.io.i.toInt}, nReg = ${dut.io.nReg.toInt}, kReg = ${dut.io.kReg.toInt}")
      dut.clockDomain.waitRisingEdge()
    }

    println(s"Computation completed in $cycles cycles")
    println(s"Cycle $cycles: Current state = ${dut.io.state.toInt}, i = ${dut.io.i.toInt}, nReg = ${dut.io.nReg.toInt}, kReg = ${dut.io.kReg.toInt}")
    // Read result
    val result = dut.io.result.toInt
    println(s"Binomial Coefficient C(5,2) = $result")
    val expectedResult = 10 // C(5,2) = 10
    if (result == expectedResult) {
      println("✓ Test PASSED: Binomial coefficient matches expected value")
    } else {
      println("✗ Test FAILED: Binomial coefficient does not match expected value")
    }


    // Example inputs: n = 6, k = 1
    dut.io.n #= 6
    dut.io.k #= 1

    // Start computation
    dut.io.start #= true
    dut.clockDomain.waitRisingEdge()
    dut.io.start #= false

    // Wait for computation to complete
    while (!dut.io.done.toBoolean) {
      println(s"Cycle $cycles: Current state = ${dut.io.state.toInt}, i = ${dut.io.i.toInt}, nReg = ${dut.io.nReg.toInt}, kReg = ${dut.io.kReg.toInt}")
      dut.clockDomain.waitRisingEdge()
    }

    // Read result
    val result2 = dut.io.result.toInt
    println(s"Binomial Coefficient C(6,1) = $result2")
    val expectedResult2 = 6 // C(6,1) = 6
    if (result2 == expectedResult2) {
      println("✓ Test PASSED: Binomial coefficient matches expected value")
    } else {
      println("✗ Test FAILED: Binomial coefficient does not match expected value")
    }
  }
}

object ShapleyFreqSim extends App {
  Config.sim.compile(ShapleyFrequency()).doSim { dut =>
  // The ShapleyFrequency calculates C(n, |s|) * (n - |s|) for given n and |s|
    // Fork a process to generate the reset and the clock on the dut
    dut.clockDomain.forkStimulus(period = 10)

    // Wait for reset to complete
    dut.clockDomain.waitRisingEdge()
    
    // Set up test inputs
    println("Setting up test inputs...")

    // Example inputs: n = 4, subset size |s| = 2
    dut.io.n #= 5
    dut.io.ss #= 2
    // Start computation
    dut.io.start #= true
    dut.clockDomain.waitRisingEdge()
    dut.io.start #= false
    // Wait for computation to complete
    while (!dut.io.done.toBoolean) {
      dut.clockDomain.waitRisingEdge()
    }
    // Read result
    val result = dut.io.result.toInt
    println(s"Shapley Frequency for n=4, |s|=2 is $result")
    val expectedResult = 30 // C(4,2) * (4 - 2) = 6 * 2 = 12
    if (result == expectedResult) {
      println("✓ Test PASSED: Shapley frequency matches expected value")
    } else {
      println("✗ Test FAILED: Shapley frequency does not match expected value")
    }
  }
}

object MaskBuilderSim extends App {
  Config.sim.compile(MaskBuilder(5)).doSim { dut =>
    // Fork a process to generate the reset and the clock on the dut
    dut.clockDomain.forkStimulus(period = 10)

    // Wait for reset to complete
    dut.clockDomain.waitRisingEdge()
    
    // Set up test inputs
    println("Setting up test inputs...")

    // Example inputs: nFeatures = 5, featureIdx = 2, subsetIdx = 5 (binary 00101)
    dut.io.featureIdx #= 2
    dut.io.subsetIdx #= 5

    // Wait for a few clock cycles to let inputs settle
    dut.clockDomain.waitRisingEdge(5)

    // Read masks
    val maskWithoutI = Array(
      dut.io.maskWithoutI(0).toBoolean,
      dut.io.maskWithoutI(1).toBoolean,
      dut.io.maskWithoutI(2).toBoolean,
      dut.io.maskWithoutI(3).toBoolean,
      dut.io.maskWithoutI(4).toBoolean
    )
    val maskWithI = Array(
      dut.io.maskWithI(0).toBoolean,
      dut.io.maskWithI(1).toBoolean,
      dut.io.maskWithI(2).toBoolean,
      dut.io.maskWithI(3).toBoolean,
      dut.io.maskWithI(4).toBoolean
    )
    
    println(s"Mask without featureIdx: [${maskWithoutI.mkString(", ")}]")
    println(s"Mask with featureIdx:    [${maskWithI.mkString(", ")}]")

    val expectedMaskWithoutI = Array(true, false, false, true, false) // binary 101 excluding index 2
    val expectedMaskWithI    = Array(true, false, true, true, false)  // binary 101 including index 2
    if (maskWithoutI.sameElements(expectedMaskWithoutI)) {
      println("✓ Test PASSED: maskWithoutI matches expected values")
    } else {
      println("✗ Test FAILED: maskWithoutI does not match expected values")
    }
    if (maskWithI.sameElements(expectedMaskWithI)) {
      println("✓ Test PASSED: maskWithI matches expected values")
    } else {
      println("✗ Test FAILED: maskWithI does not match expected values")
    }
  }
}
