package jpeg

import chisel3._
import chisel3.util._
import chisel3.experimental._
import scala.math._

class DCTChisel extends Module {
    val io = IO(new Bundle {
        val in = Flipped(Valid(new Bundle {
            val matrixIn = Input(Vec(8, Vec(8, SInt(9.W))))
        }))
        val shiftedOut = Output(Vec(8, Vec(8, SInt(9.W)))) 
        val dctOut = Valid(Vec(8, Vec(8, SInt(32.W))))
    })

    val rowDCT = Module(new DCT1D(inputWidth = 9, performShift = true))

    val transpose = Module(new TransposeBuffer)

    val colDCT = Module(new DCT1D(inputWidth = 32, performShift = false))

    // Input -> Row DCT
    rowDCT.io.in := io.in

    // Row DCT -> Transpose
    transpose.io.in.valid := rowDCT.io.dctOut.valid
    transpose.io.in.bits  := rowDCT.io.dctOut.bits

    // Transpose -> Col DCT
    colDCT.io.in.valid := transpose.io.out.valid
    colDCT.io.in.bits.matrixIn := transpose.io.out.bits
    
    io.shiftedOut := rowDCT.io.shiftedOut

    // Col DCT -> Output
    io.dctOut := colDCT.io.dctOut
}
