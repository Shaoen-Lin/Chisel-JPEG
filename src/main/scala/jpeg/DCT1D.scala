package jpeg

import chisel3._
import chisel3.util._

class DCT1D(inputWidth: Int, performShift: Boolean) extends Module {
  val io = IO(new Bundle {
    val in = Flipped(Valid(new Bundle {
      val matrixIn = Input(Vec(8, Vec(8, SInt(inputWidth.W))))
    }))
    val shiftedOut = Output(Vec(8, Vec(8, SInt(32.W))))
    val dctOut = Valid(Vec(8, Vec(8, SInt(32.W))))
  })

  // --- AAN Constants (Q10 Fixed Point, SCALE = 1024) ---
  val A1 = 724.S(32.W)
  val A2 = 554.S(32.W)
  val A3 = 724.S(32.W)
  val A4 = 1338.S(32.W)
  val A5 = 392.S(32.W)

  // --- Pipeline Registers ---
  val stage1 = Reg(Vec(8, Vec(8, SInt(32.W))))
  val stage2 = Reg(Vec(8, Vec(8, SInt(32.W))))
  val stage3 = Reg(Vec(8, Vec(8, SInt(32.W))))
  
  val stage4 = Reg(Vec(8, Vec(8, SInt(32.W))))
  val stage4_tmp_a5 = Reg(Vec(8, SInt(32.W))) 

  val stage5 = Reg(Vec(8, Vec(8, SInt(32.W))))
  val stage6 = Reg(Vec(8, Vec(8, SInt(32.W))))
  val stage7 = Reg(Vec(8, Vec(8, SInt(32.W))))
  val stage8 = Reg(Vec(8, Vec(8, SInt(32.W)))) // Output Stage

  // Valid Signal Pipeline (8 Stage)
  val valid_s1 = RegNext(io.in.valid, false.B)
  val valid_s2 = RegNext(valid_s1, false.B)
  val valid_s3 = RegNext(valid_s2, false.B)
  val valid_s4 = RegNext(valid_s3, false.B)
  val valid_s5 = RegNext(valid_s4, false.B)
  val valid_s6 = RegNext(valid_s5, false.B)
  val valid_s7 = RegNext(valid_s6, false.B)
  val valid_s8 = RegNext(valid_s7, false.B)

  io.dctOut.valid := valid_s8
  io.dctOut.bits  := stage8

  // Level Shift
  val shiftedBlock = Wire(Vec(8, Vec(8, SInt(32.W))))
  for (row <- 0 until 8) {
    for (col <- 0 until 8) {
      if (performShift) {
        shiftedBlock(row)(col) := io.in.bits.matrixIn(row)(col) -& 128.S
      } else {
        shiftedBlock(row)(col) := io.in.bits.matrixIn(row)(col)
      }
    }
  }
  io.shiftedOut := shiftedBlock

  // --- DCT Pipeline Logic ---

  // Stage 1: First Butterfly
  for (row <- 0 until 8) {
    val x = shiftedBlock(row)
    stage1(row)(0) := x(0) +& x(7); stage1(row)(7) := x(0) -& x(7)
    stage1(row)(1) := x(1) +& x(6); stage1(row)(6) := x(1) -& x(6)
    stage1(row)(2) := x(2) +& x(5); stage1(row)(5) := x(2) -& x(5)
    stage1(row)(3) := x(3) +& x(4); stage1(row)(4) := x(3) -& x(4)
  }

  // Stage 2: Second Butterfly
  for (row <- 0 until 8) {
    val t0 = stage1(row)
    stage2(row)(0) := t0(0) +& t0(3); stage2(row)(3) := t0(0) -& t0(3)
    stage2(row)(1) := t0(1) +& t0(2); stage2(row)(2) := t0(1) -& t0(2)
    stage2(row)(4) := -t0(4) -& t0(5); stage2(row)(5) := t0(5) +& t0(6)
    stage2(row)(6) := t0(6) +& t0(7); stage2(row)(7) := t0(7)
  }

  // Stage 3: Third Butterfly 
  for (row <- 0 until 8) {
    val t1 = stage2(row)
    stage3(row)(0) := t1(0) +& t1(1); stage3(row)(1) := t1(0) -& t1(1)
    stage3(row)(2) := t1(2) +& t1(3); stage3(row)(3) := t1(3)
    stage3(row)(4) := t1(4); stage3(row)(5) := t1(5)
    stage3(row)(6) := t1(6); stage3(row)(7) := t1(7)
  }

  
  val roundBias = 512.S
  
  for (row <- 0 until 8) {
    val t2 = stage3(row)

    // Pass-through
    stage4(row)(0) := t2(0)
    stage4(row)(1) := t2(1)
    stage4(row)(3) := t2(3)
    stage4(row)(7) := t2(7)

    stage4(row)(2) := (t2(2) * A1 +& roundBias) >> 10
    stage4(row)(5) := (t2(5) * A3 +& roundBias) >> 10

    stage4_tmp_a5(row) := (((t2(4) +& t2(6)) * A5) +& roundBias) >> 10
    
    stage4(row)(4) := ((t2(4) * A2 * -1.S) +& roundBias) >> 10 
    stage4(row)(6) := ((t2(6) * A4) +& roundBias) >> 10
  }

  for (row <- 0 until 8) {
    val t3_parts = stage4(row)
    val tmp = stage4_tmp_a5(row)

    stage5(row)(0) := t3_parts(0)
    stage5(row)(1) := t3_parts(1)
    stage5(row)(2) := t3_parts(2)
    stage5(row)(3) := t3_parts(3)
    stage5(row)(4) := t3_parts(4) -& tmp
    stage5(row)(5) := t3_parts(5)
    stage5(row)(6) := t3_parts(6) -& tmp
    stage5(row)(7) := t3_parts(7)
  }

  // New Stage 6: Post-Rotation Butterfly
  for (row <- 0 until 8) {
    val t3 = stage5(row)
    stage6(row)(0) := t3(0)
    stage6(row)(1) := t3(1)
    stage6(row)(2) := t3(2) +& t3(3)
    stage6(row)(3) := -t3(2) +& t3(3)
    stage6(row)(4) := t3(4)
    stage6(row)(5) := t3(5) +& t3(7)
    stage6(row)(6) := t3(6)
    stage6(row)(7) := -t3(5) +& t3(7)
  }

  // New Stage 7: Final Butterfly Calculation 
  for (row <- 0 until 8) {
    val t4 = stage6(row)
    stage7(row)(0) := t4(0)              // t5_0
    stage7(row)(1) := t4(1)              // t5_1
    stage7(row)(2) := t4(2)              // t5_2
    stage7(row)(3) := t4(3)              // t5_3
    stage7(row)(4) := t4(4) +& t4(7)     // t5_4
    stage7(row)(5) := t4(5) +& t4(6)     // t5_5
    stage7(row)(6) := t4(5) -& t4(6)     // t5_6
    stage7(row)(7) := -t4(4) +& t4(7)    // t5_7
  }

  // New Stage 8: Output Reordering
  for (row <- 0 until 8) {
    val t5 = stage7(row)
    // Output Mapping
    stage8(row)(0) := t5(0)
    stage8(row)(1) := t5(5)
    stage8(row)(2) := t5(2)
    stage8(row)(3) := t5(7)
    stage8(row)(4) := t5(1)
    stage8(row)(5) := t5(4)
    stage8(row)(6) := t5(3)
    stage8(row)(7) := t5(6)
  }
}
