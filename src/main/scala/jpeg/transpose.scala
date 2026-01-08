package jpeg

import chisel3._
import chisel3.util._
import chisel3.experimental._
import scala.math._

class TransposeBuffer extends Module {
    val io = IO(new Bundle {
        val in = Flipped(Valid(Vec(8, Vec(8, SInt(32.W))))) // 接收 Stage 1 的結果
        val out = Valid(Vec(8, Vec(8, SInt(32.W))))         // 輸出給 Stage 2
    })

    // 用 Register 存下整個 8x8 矩陣
    val buffer = Reg(Vec(8, Vec(8, SInt(32.W))))
    val validReg = RegNext(io.in.valid, false.B)

    when(io.in.valid) {
        buffer := io.in.bits
    }

    // 輸出時，交換 i 和 j 的位置 (轉置核心邏輯)
    io.out.valid := validReg
    for (row <- 0 until 8) {
        for (col <- 0 until 8) {
            // 關鍵：輸出(row)(col) = 輸入(col)(row)
            io.out.bits(row)(col) := buffer(col)(row)
        }
    }
}
