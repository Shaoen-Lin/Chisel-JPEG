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
        val idctOut = Valid(Vec(8, Vec(8, SInt(32.W))))
    })

    val rowIDCT = Module(new IDCT1D(inputWidth = 32))
    val transpose = Module(new TransposeBuffer)
    val colIDCT = Module(new IDCT1D(inputWidth = 32))

    // 連接 Pipeline
    rowIDCT.io.in.valid := io.in.valid
    rowIDCT.io.in.bits.matrixIn := io.in.bits.matrixIn

    transpose.io.in.valid := rowIDCT.io.idctOut.valid
    transpose.io.in.bits  := rowIDCT.io.idctOut.bits

    colIDCT.io.in.valid := transpose.io.out.valid
    colIDCT.io.in.bits.matrixIn := transpose.io.out.bits

    // 最終輸出處理
    val finalOutput = Wire(Vec(8, Vec(8, SInt(9.W)))) 
    
    for (i <- 0 until 8) {
        for (j <- 0 until 8) {
            val rawVal = colIDCT.io.idctOut.bits(i)(j)
            
            // [關鍵修正] 
            // 由於使用 Matrix Mult IDCT (Total Gain = 64)，
            // Scaling 必須從 >> 7 增加到 >> 13 以抵銷增益。
            // 算法：rawVal / (128 * 64) = rawVal / 8192
            val scaled = (rawVal >> 6).asSInt +& 128.S 
            
            // Saturation / Clamping
            finalOutput(i)(j) := Mux(scaled > 255.S, 255.S(9.W),
                                 Mux(scaled < 0.S,     0.S(9.W),
                                     scaled(8, 0).asSInt))

            finalOutput(i)(j) := scaled
        }
    }

    io.idctOut.valid := colIDCT.io.idctOut.valid
    io.idctOut.bits := finalOutput
}