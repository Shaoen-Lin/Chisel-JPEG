package jpeg

import chisel3._
import chisel3.util._

// ==================================================================
// Byte to Bit Serializer: 將 8-bit 資料轉成 1-bit stream
// ==================================================================
class ByteToBitSerializer extends Module {
    val io = IO(new Bundle {
        val in = Flipped(Valid(UInt(8.W)))
        val out = Valid(Bool())
        val ready = Output(Bool())
    })

    val shiftReg = Reg(UInt(8.W))
    val bitCount = RegInit(0.U(4.W))
    
    io.ready := bitCount === 0.U
    io.out.valid := false.B
    io.out.bits := false.B

    when(bitCount > 0.U) {
        io.out.valid := true.B
        io.out.bits := shiftReg(7)
        shiftReg := shiftReg << 1
        bitCount := bitCount - 1.U
    } .elsewhen(io.in.valid) {
        shiftReg := io.in.bits
        bitCount := 8.U
    }
}
