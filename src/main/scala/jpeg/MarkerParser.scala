package jpeg

import chisel3._
import chisel3.util._

// ==================================================================
// Marker Parser: 
// ==================================================================
class MarkerParser extends Module {
    val io = IO(new Bundle {
        val in = Flipped(Valid(UInt(8.W)))
        val out = Valid(UInt(8.W))
        val scanStarted = Output(Bool())
        val debugState = Output(UInt(3.W))
    })

    object ParserState extends ChiselEnum {
        val idle, checkMarker, readLen1, readLen2, skipData, inScan, handleStuffing = Value
    }
    import ParserState._

    val state = RegInit(idle)
    val lengthCtr = Reg(UInt(16.W))
    val isScan = RegInit(false.B)
    
    val isSOSHeader = RegInit(false.B)

    io.out.valid := false.B
    io.out.bits := 0.U
    io.scanStarted := isScan
    io.debugState := state.asUInt

    switch(state) {
        is(idle) {
            when(io.in.valid && io.in.bits === 0xFF.U) {
                state := checkMarker
            }
        }
        is(checkMarker) {
            when(io.in.valid) {
                val byte = io.in.bits
                when(byte === 0xDA.U) { 
                    isSOSHeader := true.B
                    state := readLen1
                } .elsewhen(byte === 0xD8.U) { 
                    state := idle 
                } .elsewhen(byte === 0xD9.U) {
                    state := idle
                } .elsewhen(byte === 0x00.U) {
                    state := idle
                } .otherwise {
                    isSOSHeader := false.B
                    state := readLen1
                }
            }
        }
        is(readLen1) {
            when(io.in.valid) {
                lengthCtr := io.in.bits << 8
                state := readLen2
            }
        }
        is(readLen2) {
            when(io.in.valid) {
                val totalLen = lengthCtr | io.in.bits
                lengthCtr := totalLen - 2.U 
                state := skipData
            }
        }
        is(skipData) {
            when(io.in.valid) {
                when(lengthCtr === 0.U) {
                    when(isSOSHeader) {
                        isScan := true.B
                        state := inScan
                        io.out.valid := true.B
                        io.out.bits := io.in.bits
                    } .otherwise {
                        when(io.in.bits === 0xFF.U) { state := checkMarker }
                        .otherwise { state := idle }
                    }
                } .otherwise {
                    lengthCtr := lengthCtr - 1.U
                }
            }
        }
        is(inScan) {
            when(io.in.valid) {
                when(io.in.bits === 0xFF.U) {
                    state := handleStuffing
                } .otherwise {
                    io.out.valid := true.B
                    io.out.bits := io.in.bits
                }
            }
        }
        is(handleStuffing) {
            when(io.in.valid) {
                when(io.in.bits === 0x00.U) {
                    io.out.valid := true.B
                    io.out.bits := 0xFF.U
                    state := inScan
                } .elsewhen(io.in.bits === 0xD9.U) {
                    isScan := false.B
                    state := idle
                } .otherwise {
                    isScan := false.B
                    state := idle
                }
            }
        }
    }
}