package jpeg

import chisel3._
import chisel3.util._

// ==================================================================
// 16-bit Word to Bit Serializer 
// ==================================================================
class WordToBitSerializer extends Module {
    val io = IO(new Bundle {
        // 輸入變成 16-bit
        val in = Flipped(Valid(UInt(16.W))) 
        val out = Valid(Bool())
        val ready = Output(Bool())
        
        // 來自 Huffman 的 EOB 通知
        val flush = Input(Bool())
    })

    val shiftReg = Reg(UInt(16.W))
    val bitCount = RegInit(0.U(5.W)) 
    
    val hasData = bitCount > 0.U

    io.ready := (bitCount <= 1.U) || io.flush

    io.out.valid := hasData && !io.flush
    io.out.bits := shiftReg(15) 

    when(io.flush) {
        when(io.in.valid) {
            shiftReg := io.in.bits
            bitCount := 16.U
            // printf("[HW-Serial-16] FLUSH! Discarded residue, but IMMEDIATE LOAD: %x\n", io.in.bits)
        } .otherwise {
            bitCount := 0.U
            shiftReg := 0.U
            // printf("[HW-Serial-16] FLUSH! Dropped remaining bits. Buffer empty.\n")
        }

    } .elsewhen(hasData) {
        shiftReg := shiftReg << 1
        bitCount := bitCount - 1.U

        // Pipeline Load 
        when(bitCount === 1.U && io.in.valid) {
            shiftReg := io.in.bits
            bitCount := 16.U
            printf("[HW-Serial-16] Reloaded word: %x\n", io.in.bits)
        }
    } .elsewhen(io.in.valid) {
        shiftReg := io.in.bits
        bitCount := 16.U
        printf("[HW-Serial-16] Loaded word: %x\n", io.in.bits)
    }
}