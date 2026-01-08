package jpeg

import chisel3._
import chisel3.util._
import chisel3.experimental._
import scala.math._

/**
  * 這是主程式 (jpeg.scala) 認得的模組
  * 它負責處理 8x8 的矩陣
  */
class DCTChisel extends Module {
    val io = IO(new Bundle {
        val in = Flipped(Valid(new Bundle {
            val matrixIn = Input(Vec(8, Vec(8, SInt(9.W))))
        }))
        val shiftedOut = Output(Vec(8, Vec(8, SInt(9.W)))) 
        val dctOut = Valid(Vec(8, Vec(8, SInt(32.W))))
    })

    // 1. 實例化第一個 DCT (處理 Rows)
    // 注意：你要把你的 class DCTChisel 改名為 class DCT1D
    val rowDCT = Module(new DCT1D(inputWidth = 9, performShift = true))

    // 2. 實例化轉置緩衝區
    val transpose = Module(new TransposeBuffer)

    // 3. 實例化第二個 DCT (處理 Cols)
    // 參數：寬度 32 bit (因為上一級出來變大了)，不要減 128 (false)
    val colDCT = Module(new DCT1D(inputWidth = 32, performShift = false))

    // --- 連接線路 ---

    // Input -> Row DCT
    rowDCT.io.in := io.in

    // Row DCT -> Transpose
    transpose.io.in.valid := rowDCT.io.dctOut.valid
    transpose.io.in.bits  := rowDCT.io.dctOut.bits

    // Transpose -> Col DCT
    colDCT.io.in.valid := transpose.io.out.valid
    colDCT.io.in.bits.matrixIn := transpose.io.out.bits
    
    // 把內部 rowDCT 的 shiftedOut 接到外面給 Testbench 看 因為 TB 要看 shift 完的結果
    io.shiftedOut := rowDCT.io.shiftedOut


    // Col DCT -> Output
    io.dctOut := colDCT.io.dctOut
}
