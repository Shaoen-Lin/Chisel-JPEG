package jpeg

import chisel3._
import chisel3.util._
import chisel3.experimental._
import scala.math._

class TransposeBuffer extends Module {
    val io = IO(new Bundle {
        val in = Flipped(Valid(Vec(8, Vec(8, SInt(32.W))))) 
        val out = Valid(Vec(8, Vec(8, SInt(32.W))))         
    })

    val buffer = Reg(Vec(8, Vec(8, SInt(32.W))))
    val validReg = RegNext(io.in.valid, false.B)

    when(io.in.valid) {
        buffer := io.in.bits
    }

    io.out.valid := validReg
    for (row <- 0 until 8) {
        for (col <- 0 until 8) {
            io.out.bits(row)(col) := buffer(col)(row)
        }
    }
}
