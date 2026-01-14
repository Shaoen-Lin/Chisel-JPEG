package jpeg

import chisel3._
import chisel3.util._

/**
  * Object for Quantization
  */
object QuantizationChisel {
    def apply(params: JPEGParams, data: Valid[Vec[Vec[SInt]]], quantTable: Vec[Vec[SInt]], out: Valid[Vec[Vec[SInt]]]) = {
        val mod = Module(new QuantizationChisel(params))
        mod.io.in := data
        mod.io.out := out
        mod.io.quantTable := quantTable
        mod
    }
}

/**
  * Object for Inverse Quantization
  */
object InverseQuantizationChisel {
    def apply(params: JPEGParams, data: Valid[Vec[Vec[SInt]]], quantTable: Vec[Vec[SInt]], out: Valid[Vec[Vec[SInt]]]) = {
        val mod = Module(new InverseQuantizationChisel(params))
        mod.io.in := data
        mod.io.out := out
        mod.io.quantTable := quantTable
        mod
    }
}

/**
  * Creates states for Quantization and Inverse Quantization
  */
object QuantState extends ChiselEnum {
    val idle, quant = Value
}

/**
  * Performs Quantization
  *
  * @param p JPEG Parameters
  * 
  * IO
  * @param data Data to be use for Quantization
  * @param quantTable Quantization Table to use
  * 
  * @return out Result of Quantization using quantTable and data
  * @return state Current state of state machine
  */
class QuantizationChisel(p: JPEGParams) extends Module {
    val io = IO(new Bundle {
        val in = Flipped(Valid(new Bundle{
            val data = Input(Vec(p.numRows, Vec(p.numCols, SInt(32.W))))
        }))
        val quantTable = Input(Vec(p.numRows, Vec(p.numCols, SInt(12.W))))
        val out = Valid(Vec(p.numRows, Vec(p.numCols, SInt(32.W))))
        val state = Output(QuantState())
    })

    // registers to hold io
    val outputReg = RegInit(VecInit(Seq.fill(p.numRows)(VecInit(Seq.fill(p.numCols)(0.S(32.W))))))
    val dataReg = RegInit(VecInit(Seq.fill(p.numRows)(VecInit(Seq.fill(p.numCols)(0.S(32.W))))))
    val quantTabReg = RegInit(VecInit(Seq.fill(p.numRows)(VecInit(Seq.fill(p.numCols)(0.S(12.W))))))
    val outValid = RegInit(false.B)

    // assigns outputs
    val stateReg = RegInit(QuantState.idle)
    io.out.valid := outValid
    io.state := stateReg
    io.out.bits := outputReg

    // row and col counters
    val rCounter = Counter(p.numRows)
    val cCounter = Counter(p.numCols)

    // Statemachine logic
    switch(stateReg){
        is(QuantState.idle){
            when(io.in.fire){
                dataReg := io.in.bits.data
                quantTabReg := io.quantTable
                stateReg := QuantState.quant
                outValid := false.B
            }
        }

        is(QuantState.quant){
            val currentData = dataReg(rCounter.value)(cCounter.value)
            val currentQuant = quantTabReg(rCounter.value)(cCounter.value)
            val combinedDivisor = currentQuant

            when(currentData < 0.S){
                outputReg(rCounter.value)(cCounter.value) := (currentData - (combinedDivisor / 2.S)) / combinedDivisor
            }
            .otherwise{
                outputReg(rCounter.value)(cCounter.value) := (currentData + (combinedDivisor / 2.S)) / combinedDivisor
            }

            when(cCounter.inc()) {
                rCounter.inc()
            }

            when(rCounter.value === (p.numRows - 1).U && cCounter.value === (p.numCols - 1).U) {
                outValid := true.B
                stateReg := QuantState.idle
            }    
        }
    }
}

/**
  * Performs Inverse Quantization
  *
  * @param p JPEG Parameters
  * 
  * IO
  * @param data Data to be use for Inverse Quantization (from ZigZag output)
  * @param quantTable Quantization Table to use
  * 
  * @return out Result of Inverse Quantization (ready for IDCT)
  * @return state Current state of state machine
  */
class InverseQuantizationChisel(p: JPEGParams) extends Module {
    val io = IO(new Bundle {
        val in = Flipped(Valid(new Bundle{
            val data = Input(Vec(p.numRows, Vec(p.numCols, SInt(16.W))))
        }))
        val out = Valid(Vec(p.numRows, Vec(p.numCols, SInt(20.W))))
        
        val quantTable = Input(Vec(p.numRows, Vec(p.numCols, SInt(12.W))))
        val state = Output(QuantState())
    })

    val outputReg = RegInit(VecInit(Seq.fill(p.numRows)(VecInit(Seq.fill(p.numCols)(0.S(20.W))))))
    val dataReg = RegInit(VecInit(Seq.fill(p.numRows)(VecInit(Seq.fill(p.numCols)(0.S(16.W))))))
    val quantTabReg = RegInit(VecInit(Seq.fill(p.numRows)(VecInit(Seq.fill(p.numCols)(0.S(12.W))))))
    val outValid = RegInit(false.B)

    val stateReg = RegInit(QuantState.idle)
    val rCounter = Counter(p.numRows)
    val cCounter = Counter(p.numCols)
    
    io.state := stateReg
    io.out.valid := outValid
    io.out.bits := outputReg

    switch(stateReg){
        is(QuantState.idle){
            outValid := false.B 
            
            when(io.in.valid){
                dataReg := io.in.bits.data
                quantTabReg := io.quantTable
                stateReg := QuantState.quant
                
                rCounter.reset()
                cCounter.reset()
            }
        }

        is(QuantState.quant){
            val data16 = dataReg(rCounter.value)(cCounter.value)
            val quant12 = quantTabReg(rCounter.value)(cCounter.value)
            val result = (data16.asSInt * quant12.asSInt).asSInt
            
            outputReg(rCounter.value)(cCounter.value) := result
            
            when(cCounter.inc()) {
                rCounter.inc()
            }

            when(rCounter.value === (p.numRows - 1).U && cCounter.value === (p.numCols - 1).U) {
                outValid := true.B
                stateReg := QuantState.idle
            }
        }
    }
}