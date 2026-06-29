package fpgashapley

import spinal.core._
import spinal.lib._
import spinal._
import spinal.lib.experimental.math._
import scala.collection.mutable.ArrayBuffer


// Hardware definition
case class Shapley() extends Component {
  val nFeatures = 4 // Example number of features
  val io = new Bundle {
    val input_values = in Vec(SInt(16 bits), nFeatures) // Example input values for 4 features
    val background = in Vec(SInt(16 bits), nFeatures) // Background values for
    val output = out Vec(SInt(16 bits), nFeatures) // Shapley values for 4 input features
  }

  val exactShapley = new ExactShapley(nFeatures)
  exactShapley.io.input_values := io.input_values
  exactShapley.io.background := io.background
  io.output := exactShapley.io.output
}



case class MakePrediction(nFeatures: Int) extends Component {
  val io = new Bundle {
    val input = in Vec(SInt(16 bits), nFeatures) // Example input vector
    val output = out(SInt(16 bits)) // Output prediction
  }

  io.output := io.input.reduceBalancedTree(_ + _) // Simple sum of inputs as prediction
}

/**
 * InputMasker is a SpinalHDL component that conditionally selects between input and background values
 * for each feature based on a provided mask.
 *
 * @param width      Bit width of each feature element.
 * @param nFeatures  Number of features (vector size).
 *
 * I/O:
 *   - io.input:      Input vector of UInt values, one per feature.
 *   - io.mask:       Boolean mask vector; if true, selects input, otherwise background.
 *   - io.background: Background vector of UInt values, used when mask is false.
 *   - io.output:     Output vector of UInt values, where each element is either input or background
 *                    depending on the corresponding mask bit.
 *
 * Functionality:
 *   For each feature index i:
 *     - If io.mask(i) is true, io.output(i) := io.input(i)
 *     - Otherwise,      io.output(i) := io.background(i)
 */
case class InputMasker(nFeatures: Int) extends Component {
  val io = new Bundle {
    val input = in port core.Vec(SInt(16 bits), nFeatures)
    val mask  = in port core.Vec(core.Bool(), nFeatures)
    val background = in port core.Vec(SInt(16 bits), nFeatures)
    val output = out port core.Vec(SInt(16 bits), nFeatures)
  }
  // Initialize output with background values
  for (i <- 0 until nFeatures) {
    io.output(i) := io.background(i)
  }
  // Apply mask to input
  for (i <- 0 until nFeatures) {
    when(io.mask(i)) {
      io.output(i) := io.input(i)
    }
  }
}


// Copied from https://forums.parallax.com/discussion/166176/random-lfsr-on-p2/p63
// Xoroshiro64PlusPlus PRNG implementation to create a random number generator
class  Xoroshiro64PlusPlus extends Component {
  val io = new Bundle {
    val prng = out UInt(32 bits)
    val next = in Bool
  }

  // The PRNG state
  val s0 = Reg(UInt(32 bits)) init(1)
  val s1 = Reg(UInt(32 bits)) init(0)

  // Xoroshiro64PlusPlus magic numbers
  val a = 26
  val b = 9
  val c = 13
  val d = 17

  when(io.next) {
    s0 := s0.rotateLeft(a) ^ (s1 ^ s0) ^ ((s1 ^ s0) |<< b)
    s1 := (s1 ^ s0).rotateLeft(c)
  }
  io.prng := (s0 + s1).rotateLeft(d) + s0
}



/**
  * BinomialCoefficient is a SpinalHDL hardware component that computes the binomial coefficient "n choose k".
  *
  * @param nWidth      Bit width of the input 'n'.
  * @param kWidth      Bit width of the input 'k'.
  * @param resultWidth Bit width of the output result.
  *
  * I/O Ports:
  *   - io.n      : Input UInt(nWidth bits), the 'n' parameter.
  *   - io.k      : Input UInt(kWidth bits), the 'k' parameter.
  *   - io.start  : Input Bool, starts the computation when high.
  *   - io.result : Output UInt(resultWidth bits), the computed binomial coefficient.
  *   - io.done   : Output Bool, high when computation is finished.
  *
  * Operation:
  *   - On 'io.start', initializes internal registers and begins computation.
  *   - Iteratively computes the binomial coefficient using the multiplicative formula:
  *       C(n, k) = n! / (k! * (n-k)!)
  *   - It does so by updating the result register in a loop:
  * 	  uint32_t res = 1;
  *     for (uint32_t i = 0; i < k; ++i) {
  *       res *= (n - i);
  *       res /= (i + 1);
  *     }
  *   - Asserts 'io.done' when computation is complete.
  *   - Waits for 'io.start' to be deasserted before returning to idle.
  */
case class BinomialCoefficient(val nWidth: Int, val kWidth: Int, val resultWidth: Int) extends Component {
    val io = new Bundle {
        val n      = in UInt(nWidth bits)
        val k      = in UInt(kWidth bits)
        val start  = in Bool()
        val result = out UInt(resultWidth bits)
        val done   = out Bool()
        val state = out UInt(2 bits) // For debugging
        val i = out UInt(nWidth bits) // For debugging
        val nReg = out UInt(nWidth bits) // For debugging
        val kReg = out UInt(kWidth bits) // For debugging
    }

    val State = new SpinalEnum {
        val IDLE, COMPUTE, DONE = newElement()
    }

    val nReg      = Reg(UInt(nWidth bits)) init(0)
    val kReg      = Reg(UInt(kWidth bits)) init(0)
    val resReg    = Reg(UInt(resultWidth bits)) init(1)
    val i         = Reg(UInt(nWidth bits)) init(0)
    val state     = Reg(State()) init(State.IDLE)

    io.result := resReg
    io.done   := (state === State.DONE)
    io.state  := state.asBits.asUInt // For debugging
    io.i      := i // For debugging
    io.nReg   := nReg // For debugging
    io.kReg   := kReg // For debugging

    switch(state) {
        is(State.IDLE) {
            when(io.start) {
                nReg   := io.n
                kReg   := io.k
                resReg := 1
                i      := 0
                state  := State.COMPUTE  // Go to setup first
            }
        }
        is(State.COMPUTE) {
            when(i < kReg) {
                // res = res * (n - i) / (i + 1)
                val temp = (resReg * (nReg - i))
                resReg := (temp / (i + 1)).resize(resultWidth)
                i := i + 1
            } otherwise {
                state := State.DONE
            }
        }
        is(State.DONE) {
            when(!io.start) {
                state := State.IDLE
            }
        }
    }
}


/**
  * The `ShapleyFrequency` component calculates a value related to the Shapley value frequency for a subset of players.
  * Mind that it returns an inverse value, i.e. C(n, |s|) * (n - |s|) instead of 1 / (C(n, |s|) * (n - |s|)).
  *
  * Inputs:
  *   - `n`: Total number of players `n=|N|` (UInt, 8 bits).
  *   - `ss`: Size of the subset `s` (UInt, 8 bits).
  *
  * Output:
  *   - `result`: Computed result as a signed 16-bit integer (SInt).
  *
  * Functionality:
  *   - Computes the binomial coefficient C(n, |s|) using the `BinomialCoefficient` module.
  *   - Calculates the number of players not in the subset: `n - |s|`.
  *   - Multiplies the binomial coefficient result by `(n - |s|)`.
  *   - Outputs the final result as a signed integer.
  *
  */
case class ShapleyFrequency() extends Component {
  val io = new Bundle {
    val n = in UInt(8 bits)
    val ss = in UInt(8 bits) 
    val start = in Bool()
    val result = out SInt(16 bits)
    val done = out Bool()
    // For debugging
    val binCofstate = out UInt(2 bits)
    val ShapFreqState = out UInt(2 bits)
  }
  
  val binomCoef = BinomialCoefficient(8, 8, 16)
  binomCoef.io.n := io.n
  binomCoef.io.k := io.ss
  binomCoef.io.start := False

  val State = new SpinalEnum {
    val IDLE, WAIT_BINOM, MULTIPLY, DONE = newElement()
  }
  val state = Reg(State()) init(State.IDLE)
  val multResult = Reg(UInt(16 bits)) init(0)

  io.binCofstate := binomCoef.io.state // For debugging
  io.ShapFreqState := state.asBits.asUInt // For debugging
  
  switch(state) {
    is(State.IDLE) {
      when(io.start) {
        binomCoef.io.start := True
        state := State.WAIT_BINOM
      }
    }
    is(State.WAIT_BINOM) {
      binomCoef.io.start := False
      when(binomCoef.io.done) {
        state := State.MULTIPLY
      }
    }
    is(State.MULTIPLY) {
      // Multiplication happens here
      val nMinusS = io.n - io.ss
      multResult := (binomCoef.io.result * nMinusS).resize(16 bits)
      state := State.DONE
    }
    is(State.DONE) {
      // Multiplication is "done"
      when(!io.start) {
        state := State.IDLE
      }
    }
  }
  
  io.result := multResult.asSInt
  io.done := (state === State.DONE)
}



/**
  * Converts an input UInt of length `nFeatures` into a Vec of Bool, where each Bool represents
  * the value of the corresponding bit in the input UInt.
  *
  * @param nFeatures The number of features (bits) to convert.
  *
  * I/O:
  *   - io.n: Input UInt of width `nFeatures`.
  *   - io.result: Output Vec of Bool, each representing a bit of the input UInt.
  *
  * Example:
  *   If io.n = "1011" (for nFeatures = 4), then io.result = Vec(True, True, False, True)
  *   (assuming LSB at index 0).
  */
class AsBoolVector(nFeatures: Int) extends Component {
  val io = new Bundle {
    val n = in UInt(nFeatures bits)
    val result = out Vec(Bool(), nFeatures)
  }

  val res = Vec(Bool(), nFeatures)
  for (i <- 0 until nFeatures) {
    res(i) := (io.n(i) === True)
  }
  io.result := res
}

case class MaskBuilder(nFeatures: Int) extends Component {
  val io = new Bundle {
    val subsetIdx = in UInt((nFeatures - 1) bits)
    val featureIdx = in UInt(log2Up(nFeatures) bits)
    val maskWithoutI = out Vec(Bool(), nFeatures)
    val maskWithI    = out Vec(Bool(), nFeatures)
  }

  val subsetBits = io.subsetIdx.asBits
  for (k <- 1 until nFeatures) {
    val bitIdx = UInt(log2Up(nFeatures) bits)
    when(k < io.featureIdx) {
      bitIdx := k
    } otherwise {
      bitIdx := k - 1
    }
    
    when(k === io.featureIdx) {
      io.maskWithoutI(k) := False
      io.maskWithI(k)    := True
    } otherwise {
      // bitIdx is always < nFeatures - 1, so resize is safe
      io.maskWithoutI(k) := subsetBits(bitIdx.resize(log2Up(nFeatures) - 1 bits))
      io.maskWithI(k)    := subsetBits(bitIdx.resize(log2Up(nFeatures) - 1 bits))
    }
  }
  // Feature 0 (special case)
  // We have to handle this outside the loop as featureIdx might be 0
  // and therefore bitIdx:=(k-1) causes an error (even though it cannot actually become negative)
  when(io.featureIdx === 0) {
    io.maskWithoutI(0) := False
    io.maskWithI(0)    := True
  } otherwise {
    io.maskWithoutI(0) := subsetBits(0)
    io.maskWithI(0)    := subsetBits(0)
  }
}
  

/**
 * ExactShapley calculates the exact Shapley values for a set of features.
 *
 * @param nFeatures Number of features (players) for which to compute Shapley values.
 *
 * This component computes the Shapley value for each feature by iterating over all possible subsets
 * (using random masks) and accumulating the marginal contributions of each feature. The computation
 * involves:
 *   - Masking input features to simulate subsets.
 *   - Using background values for masked features.
 *   - Calculating predictions with and without each feature.
 *   - Weighting the marginal contribution by the Shapley frequency.
 *
 * Ports:
 *   - io.input_values: Input values for the features (Vec[SInt(16 bits), nFeatures]).
 *   - io.background: Background values for the features (Vec[SInt(16 bits), nFeatures]).
 *   - io.output: Output Shapley values for each feature (Vec[SInt(16 bits), nFeatures]).
 *
 * Internal modules used:
 *   - ShapleyFrequency: Computes the weighting for each subset size.
 *   - InputMasker: Applies the mask to the input values.
 *   - Xoroshiro64PlusPlus: PRNG for generating random masks.
 *   - MakePrediction: Computes the prediction for a given input vector.
 *
 * Note: This implementation currently uses random masks to iterate over subsets and assumes
 * only one background sample. The division by shapleyFreq.io.result is a placeholder until
 * a proper multiplier is implemented.
 */
case class ExactShapley(nFeatures: Int) extends Component {
  val io = new Bundle {
    val input_values = in Vec(SInt(16 bits), nFeatures) // Input values for the players
    // Background values. For now, we only use one sample and do not randomly draw from multiple samples.
    val background = in Vec(SInt(16 bits), nFeatures) 
    val start = in Bool()
    val output = out Vec(SInt(16 bits), nFeatures) // Output values
    val done = out Bool()
    // Debugging outputs
    val state = out UInt(3 bits)
    val featureIdx = out UInt(log2Up(nFeatures) bits)
    val subsetIdx = out UInt((nFeatures - 1) bits)
    val binCofstate = out UInt(2 bits)
    val ShapFreqState = out UInt(2 bits)
  }

  // Registers
  val result_register = Vec(Reg(SInt(16 bits)) init(0), nFeatures)
  val featureIdx  = Reg(UInt(log2Up(nFeatures) bits)) init(0)
  val numSubsets = 1 << (nFeatures - 1)
  val subsetIdx = Reg(UInt(log2Up(numSubsets) bits)) init(0) // index counting from 0 to 2^(n-1)-1

  io.featureIdx:= featureIdx
  io.subsetIdx := subsetIdx

  // Mask vectors
  val maskWithoutI = Vec(Bool(), nFeatures)
  val maskWithI    = Vec(Bool(), nFeatures)
  // Masked input vectors
  val maskedVecWithoutI = Vec(SInt(16 bits), nFeatures)
  val maskedVecWithI    = Vec(SInt(16 bits), nFeatures)

  // Connect the the indices to the mask builder and the mask builder to the mask vectors
  val maskBuilder = MaskBuilder(nFeatures)
  maskBuilder.io.subsetIdx := subsetIdx
  maskBuilder.io.featureIdx := featureIdx
  for (k <- 0 until nFeatures) {
    maskWithoutI(k) := maskBuilder.io.maskWithoutI(k)
    maskWithI(k)    := maskBuilder.io.maskWithI(k)
  }

  // Build masked input vectors
  for (k <- 0 until nFeatures) {
    when(maskWithoutI(k)) {
      maskedVecWithoutI(k) := io.input_values(k)
    } otherwise {
      maskedVecWithoutI(k) := io.background(k)
    }
    when(maskWithI(k)) {
      maskedVecWithI(k) := io.input_values(k)
    } otherwise {
      maskedVecWithI(k) := io.background(k)
    }
  }

  // Subset size (without i)
  val subsetSize = maskWithoutI.map(b => b.asUInt).reduceBalancedTree(_ + _).resize(8 bits)

  // Shapley frequency calculator
  val shapleyFreq = new ShapleyFrequency()
  shapleyFreq.io.n := U(nFeatures, 8 bits)
  shapleyFreq.io.ss := subsetSize
  shapleyFreq.io.start := False

  // Prediction modules (single instances)
  val predWithoutI = new MakePrediction(nFeatures)
  predWithoutI.io.input := maskedVecWithoutI

  val predWithI = new MakePrediction(nFeatures)
  predWithI.io.input := maskedVecWithI

  // Difference
  val marginal = predWithI.io.output - predWithoutI.io.output

  // FSM
  val State = new SpinalEnum {
    val IDLE, START_FREQ, WAIT_FREQ, ACCUMULATE, NEXT_SUBSET, NEXT_FEATURE, DONE = newElement()
  }
  val state = Reg(State()) init(State.IDLE)
  io.done := (state === State.DONE)
  io.state := state.asBits.asUInt // For debugging
  io.binCofstate := shapleyFreq.io.binCofstate // For debugging
  io.ShapFreqState := shapleyFreq.io.ShapFreqState // For debugging

  switch(state) {
    is(State.IDLE) { // 0
      when(io.start) {
        featureIdx := 0
        subsetIdx  := 0
        // Clear results
        for (i <- 0 until nFeatures) {
          result_register(i) := 0
        }
        state := State.START_FREQ
      }
    }

    is(State.START_FREQ) { // 1
      shapleyFreq.io.start := True
      state := State.WAIT_FREQ
    }

    is(State.WAIT_FREQ) { // 2
      shapleyFreq.io.start := False
      when(shapleyFreq.io.done) {
        state := State.ACCUMULATE
      }
    }

    is(State.ACCUMULATE) { // 3
      val freq = shapleyFreq.io.result
      // Guard division against zero
      when(freq =/= 0) {
        val contrib = (marginal / freq).resize(16 bits)
        result_register(featureIdx) := result_register(featureIdx) + contrib
      }
      state := State.NEXT_SUBSET
    }

    is(State.NEXT_SUBSET) { // 4
      when(subsetIdx === U(numSubsets - 1)) { // Last subset for this feature, go to next feature
        subsetIdx := 0
        state := State.NEXT_FEATURE
      } otherwise { // Next subset
        subsetIdx := subsetIdx + 1
        state := State.START_FREQ
      }
    }

    is(State.NEXT_FEATURE) { // 5
      when(featureIdx === U(nFeatures - 1)) { // Last feature, done
        state := State.DONE
      } otherwise {
        featureIdx := featureIdx + 1
        state := State.START_FREQ
      }
    }

    is(State.DONE) { // 6
      when(!io.start) { // Wait for start to be deasserted
        state := State.IDLE
      } otherwise {
        // Stay in DONE state
      }
    }
  }

  io.output := result_register
}

object ShapleyVerilog extends App {
  Config.spinal.generateVerilog(Shapley())
}

object ShapleyVhdl extends App {
  Config.spinal.generateVhdl(Shapley())
}
