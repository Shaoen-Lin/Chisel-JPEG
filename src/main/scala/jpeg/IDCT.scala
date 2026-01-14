package jpeg

import chisel3._
import chisel3.util._

object IDCTChisel {
    def apply(matrixIn: Valid[Vec[Vec[SInt]]], idctOut: Valid[Vec[Vec[SInt]]]) = {
        val mod = Module(new IDCTChisel)
        mod.io.in := matrixIn
        mod.io.idctOut := idctOut
        mod
    }
}

class IDCTChisel extends Module {
    val io = IO(new Bundle {
        val in = Flipped(Valid(new Bundle {
            val matrixIn = Input(Vec(8, Vec(8, SInt(32.W))))
        }))
        val idctOut = Valid(Vec(8, Vec(8, SInt(9.W))))
    })

    // ------------------------------------------------------------------------
    // [Pre-processing] AAN Scaling Correction
    // ------------------------------------------------------------------------
    val scalingFactors = VecInit(Seq(
        4096.S, 3761.S, 5793.S, 2512.S, 4096.S, 18920.S, 5793.S, 12610.S
    ))
    val scaledInput = Wire(Vec(8, Vec(8, SInt(32.W))))
    
    for (i <- 0 until 8) {
        for (j <- 0 until 8) {
            val factor = (scalingFactors(i) * scalingFactors(j))
            val mult1 = io.in.bits.matrixIn(i)(j) * scalingFactors(i) // Q0 * Q12 = Q12
            val mult2 = (mult1 * scalingFactors(j)) >> 12             // Q12 * Q12 >> 12 = Q12 
        
            scaledInput(i)(j) := (mult2 >> 12).asSInt 
        }
    }
    
    // ------------------------------------------------------------------------
    // [Core Logic] 
    // ------------------------------------------------------------------------
    val rowIDCT = Module(new IDCT1D(inputWidth = 32))
    val transpose = Module(new TransposeBuffer)
    val colIDCT = Module(new IDCT1D(inputWidth = 32))

    rowIDCT.io.in.valid := io.in.valid
    rowIDCT.io.in.bits.matrixIn := scaledInput 

    transpose.io.in.valid := rowIDCT.io.idctOut.valid
    transpose.io.in.bits  := rowIDCT.io.idctOut.bits

    colIDCT.io.in.valid := transpose.io.out.valid
    colIDCT.io.in.bits.matrixIn := transpose.io.out.bits

    // ------------------------------------------------------------------------
    // [Post-processing] Final Shift & Saturation
    // ------------------------------------------------------------------------
    val finalOutput = Wire(Vec(8, Vec(8, SInt(9.W)))) 
    
    for (i <- 0 until 8) {
        for (j <- 0 until 8) {
            val rawVal = colIDCT.io.idctOut.bits(i)(j)
            
            val scaled = ((rawVal + 32.S) >> 6).asSInt +& 128.S 
        
            finalOutput(i)(j) := Mux(scaled > 127.S, 127.S(9.W),
                                 Mux(scaled < -128.S, -128.S(9.W),
                                     scaled(8, 0).asSInt))
        }
    }

    io.idctOut.valid := colIDCT.io.idctOut.valid
    io.idctOut.bits := finalOutput
}