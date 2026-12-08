// ADS I Class Project
// Pipelined RISC-V Core with Hazard Detection and Resolution
//
// Chair of Electronic Design Automation, RPTU in Kaiserslautern
// File created on 10/31/2025 by Tobias Jauch (tobias.jauch@rptu.de)

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec

import Assignment02._

// to present negative numbers as UInt
object TestUtil {
  def s32(x: Int): UInt = (x.toLong & 0xFFFFFFFFL).U(32.W)
}
import TestUtil._

// Test ADD operation
class ALUAddTest extends AnyFlatSpec with ChiselScalatestTester {
  "ALU_Add_Tester" should "test ADD operation" in {
    test(new ALU).withAnnotations(Seq(WriteVcdAnnotation)) { dut =>
      dut.clock.setTimeout(0)

      // --- basic ---
      dut.io.operandA.poke(10.U)
      dut.io.operandB.poke(10.U)
      dut.io.operation.poke(ALUOp.ADD)
      dut.io.aluResult.expect(20.U)
      dut.io.overflow.expect(0.U)
      dut.io.negative.expect(0.U)
      dut.clock.step(1)

      dut.io.operandA.poke(0.U)
      dut.io.operandB.poke(0.U)
      dut.io.aluResult.expect(0.U)
      dut.clock.step(1)

      // --- overflow ---
      // positive + positive = negative
      dut.io.operandA.poke("h7FFFFFFF".U)
      dut.io.operandB.poke(1.U)
      dut.io.aluResult.expect("h80000000".U)
      dut.io.overflow.expect(1.U)
      dut.io.negative.expect(1.U)
      dut.clock.step(1)

      // negative + negative = positive
      dut.io.operandA.poke("h80000000".U)
      dut.io.operandB.poke("h80000000".U)
      dut.io.aluResult.expect(0.U)
      dut.io.overflow.expect(1.U)
      dut.clock.step(1)

      // unsigned wrap-around, but NO signed overflow (-1 + 1 = 0)
      dut.io.operandA.poke("hFFFFFFFF".U)
      dut.io.operandB.poke(1.U)
      dut.io.aluResult.expect(0.U)
      dut.io.overflow.expect(0.U)
      dut.clock.step(1)

      // --- negative numbers ---
      dut.io.operandA.poke(s32(-5))
      dut.io.operandB.poke(s32(3))
      dut.io.aluResult.expect(s32(-2))
      dut.io.negative.expect(1.U)
      dut.io.overflow.expect(0.U)
      dut.clock.step(1)

      dut.io.operandA.poke(s32(-5))
      dut.io.operandB.poke(s32(-3))
      dut.io.aluResult.expect(s32(-8))
      dut.io.negative.expect(1.U)
      dut.clock.step(1)

      dut.io.operandA.poke(s32(-5))
      dut.io.operandB.poke(s32(5))
      dut.io.aluResult.expect(0.U)
      dut.io.negative.expect(0.U)
      dut.clock.step(1)
    }
  }
}

// Test SUB operation
class ALUSubTest extends AnyFlatSpec with ChiselScalatestTester {
  "ALU_Sub_Tester" should "test SUB operation" in {
    test(new ALU).withAnnotations(Seq(WriteVcdAnnotation)) { dut =>
      dut.clock.setTimeout(0)

      dut.io.operation.poke(ALUOp.SUB)

      // --- basic ---
      dut.io.operandA.poke(10.U)
      dut.io.operandB.poke(3.U)
      dut.io.aluResult.expect(7.U)
      dut.io.overflow.expect(0.U)
      dut.io.negative.expect(0.U)
      dut.clock.step(1)

      dut.io.operandA.poke(10.U)
      dut.io.operandB.poke(10.U)
      dut.io.aluResult.expect(0.U)
      dut.clock.step(1)

      // result below zero (no signed overflow)
      dut.io.operandA.poke(3.U)
      dut.io.operandB.poke(5.U)
      dut.io.aluResult.expect(s32(-2))
      dut.io.negative.expect(1.U)
      dut.io.overflow.expect(0.U)
      dut.clock.step(1)

      // --- overflow ---
      // most negative - 1 = wraps to most positive
      dut.io.operandA.poke("h80000000".U)
      dut.io.operandB.poke(1.U)
      dut.io.aluResult.expect("h7FFFFFFF".U)
      dut.io.overflow.expect(1.U)
      dut.io.negative.expect(0.U)
      dut.clock.step(1)

      // most positive - (-1) = wraps to most negative
      dut.io.operandA.poke("h7FFFFFFF".U)
      dut.io.operandB.poke(s32(-1))
      dut.io.aluResult.expect("h80000000".U)
      dut.io.overflow.expect(1.U)
      dut.io.negative.expect(1.U)
      dut.clock.step(1)

      // --- negative numbers ---
      dut.io.operandA.poke(s32(-5))
      dut.io.operandB.poke(s32(3))
      dut.io.aluResult.expect(s32(-8))
      dut.io.negative.expect(1.U)
      dut.io.overflow.expect(0.U)
      dut.clock.step(1)

      dut.io.operandA.poke(s32(-5))
      dut.io.operandB.poke(s32(-3))
      dut.io.aluResult.expect(s32(-2))
      dut.clock.step(1)

      dut.io.operandA.poke(s32(3))
      dut.io.operandB.poke(s32(-5))
      dut.io.aluResult.expect(8.U)
      dut.io.negative.expect(0.U)
      dut.clock.step(1)
    }
  }
}

// Test AND operation
class ALUAndTest extends AnyFlatSpec with ChiselScalatestTester {
  "ALU_And_Tester" should "test AND operation" in {
    test(new ALU).withAnnotations(Seq(WriteVcdAnnotation)) { dut =>
      dut.clock.setTimeout(0)

      dut.io.operation.poke(ALUOp.AND)

      // --- basic ---
      dut.io.operandA.poke("hF0F0F0F0".U)
      dut.io.operandB.poke("h0FF00FF0".U)
      dut.io.aluResult.expect("h00F000F0".U)
      dut.io.overflow.expect(0.U)
      dut.clock.step(1)

      dut.io.operandA.poke("hFFFFFFFF".U)
      dut.io.operandB.poke(0.U)
      dut.io.aluResult.expect(0.U)
      dut.clock.step(1)

      // --- negative numbers ---
      // -1 is all ones, so (-1 & x) == x
      dut.io.operandA.poke(s32(-1))
      dut.io.operandB.poke("h12345678".U)
      dut.io.aluResult.expect("h12345678".U)
      dut.io.negative.expect(0.U)
      dut.clock.step(1)

      // result has sign bit set
      dut.io.operandA.poke(s32(-1))
      dut.io.operandB.poke(s32(-8))
      dut.io.aluResult.expect(s32(-8))
      dut.io.negative.expect(1.U)
      dut.clock.step(1)
    }
  }
}

// Test OR operation
class ALUOrTest extends AnyFlatSpec with ChiselScalatestTester {
  "ALU_Or_Tester" should "test OR operation" in {
    test(new ALU).withAnnotations(Seq(WriteVcdAnnotation)) { dut =>
      dut.clock.setTimeout(0)

      dut.io.operation.poke(ALUOp.OR)

      // --- basic ---
      dut.io.operandA.poke("hF0F0F0F0".U)
      dut.io.operandB.poke("h0FF00FF0".U)
      dut.io.aluResult.expect("hFFF0FFF0".U)
      dut.io.overflow.expect(0.U)
      dut.clock.step(1)

      dut.io.operandA.poke(0.U)
      dut.io.operandB.poke(0.U)
      dut.io.aluResult.expect(0.U)
      dut.clock.step(1)

      // --- negative numbers ---
      // -1 is all ones, so (-1 | x) == -1
      dut.io.operandA.poke(s32(-1))
      dut.io.operandB.poke("h12345678".U)
      dut.io.aluResult.expect(s32(-1))
      dut.io.negative.expect(1.U)
      dut.clock.step(1)

      dut.io.operandA.poke(s32(-16))
      dut.io.operandB.poke(5.U)
      dut.io.aluResult.expect(s32(-11))   // 0xFFFFFFF0 | 0x5 = 0xFFFFFFF5
      dut.io.negative.expect(1.U)
      dut.clock.step(1)
    }
  }
}

// Test XOR operation
class ALUXorTest extends AnyFlatSpec with ChiselScalatestTester {
  "ALU_Xor_Tester" should "test XOR operation" in {
    test(new ALU).withAnnotations(Seq(WriteVcdAnnotation)) { dut =>
      dut.clock.setTimeout(0)

      dut.io.operation.poke(ALUOp.XOR)

      // --- basic ---
      dut.io.operandA.poke("hF0F0F0F0".U)
      dut.io.operandB.poke("h0FF00FF0".U)
      dut.io.aluResult.expect("hFF00FF00".U)
      dut.io.overflow.expect(0.U)
      dut.clock.step(1)

      // x ^ x = 0
      dut.io.operandA.poke("hDEADBEEF".U)
      dut.io.operandB.poke("hDEADBEEF".U)
      dut.io.aluResult.expect(0.U)
      dut.clock.step(1)

      // --- negative numbers ---
      // -1 ^ x == ~x
      dut.io.operandA.poke(s32(-1))
      dut.io.operandB.poke("h12345678".U)
      dut.io.aluResult.expect("hEDCBA987".U)
      dut.io.negative.expect(1.U)
      dut.clock.step(1)

      dut.io.operandA.poke(s32(-1))
      dut.io.operandB.poke(s32(-1))
      dut.io.aluResult.expect(0.U)
      dut.io.negative.expect(0.U)
      dut.clock.step(1)
    }
  }
}

// Test SLL operation
class ALUSllTest extends AnyFlatSpec with ChiselScalatestTester {
  "ALU_Sll_Tester" should "test SLL operation" in {
    test(new ALU).withAnnotations(Seq(WriteVcdAnnotation)) { dut =>
      dut.clock.setTimeout(0)

      dut.io.operation.poke(ALUOp.SLL)

      // --- basic ---
      dut.io.operandA.poke(1.U)
      dut.io.operandB.poke(4.U)
      dut.io.aluResult.expect(16.U)
      dut.clock.step(1)

      // shift by 0 leaves the value unchanged
      dut.io.operandA.poke("h12345678".U)
      dut.io.operandB.poke(0.U)
      dut.io.aluResult.expect("h12345678".U)
      dut.clock.step(1)

      // bits shifted out at the top are discarded
      dut.io.operandA.poke("h0000000F".U)
      dut.io.operandB.poke(28.U)
      dut.io.aluResult.expect("hF0000000".U)
      dut.io.negative.expect(1.U)
      dut.clock.step(1)

      dut.io.operandA.poke("hFFFFFFFF".U)
      dut.io.operandB.poke(31.U)
      dut.io.aluResult.expect("h80000000".U)
      dut.clock.step(1)

      // only the lower 5 bits of operandB are used (33 -> 1)
      dut.io.operandA.poke(1.U)
      dut.io.operandB.poke(33.U)
      dut.io.aluResult.expect(2.U)
      dut.clock.step(1)

      // --- negative numbers ---
      dut.io.operandA.poke(s32(-1))
      dut.io.operandB.poke(4.U)
      dut.io.aluResult.expect(s32(-16))   // 0xFFFFFFF0
      dut.io.negative.expect(1.U)
      dut.clock.step(1)
    }
  }
}

// Test SRL operation
class ALUSrlTest extends AnyFlatSpec with ChiselScalatestTester {
  "ALU_Srl_Tester" should "test SRL operation" in {
    test(new ALU).withAnnotations(Seq(WriteVcdAnnotation)) { dut =>
      dut.clock.setTimeout(0)

      dut.io.operation.poke(ALUOp.SRL)

      // --- basic ---
      dut.io.operandA.poke(128.U)
      dut.io.operandB.poke(4.U)
      dut.io.aluResult.expect(8.U)
      dut.clock.step(1)

      dut.io.operandA.poke("h12345678".U)
      dut.io.operandB.poke(0.U)
      dut.io.aluResult.expect("h12345678".U)
      dut.clock.step(1)

      dut.io.operandA.poke("h80000000".U)
      dut.io.operandB.poke(31.U)
      dut.io.aluResult.expect(1.U)
      dut.clock.step(1)

      // --- negative numbers ---
      // logical shift fills with ZEROS, even for negative values
      dut.io.operandA.poke(s32(-16))      // 0xFFFFFFF0
      dut.io.operandB.poke(4.U)
      dut.io.aluResult.expect("h0FFFFFFF".U)
      dut.io.negative.expect(0.U)
      dut.clock.step(1)

      dut.io.operandA.poke(s32(-1))
      dut.io.operandB.poke(1.U)
      dut.io.aluResult.expect("h7FFFFFFF".U)
      dut.io.negative.expect(0.U)
      dut.clock.step(1)
    }
  }
}

// Test SRA operation
class ALUSraTest extends AnyFlatSpec with ChiselScalatestTester {
  "ALU_Sra_Tester" should "test SRA operation" in {
    test(new ALU).withAnnotations(Seq(WriteVcdAnnotation)) { dut =>
      dut.clock.setTimeout(0)

      dut.io.operation.poke(ALUOp.SRA)

      // --- basic (positive values behave like SRL) ---
      dut.io.operandA.poke(64.U)
      dut.io.operandB.poke(4.U)
      dut.io.aluResult.expect(4.U)
      dut.clock.step(1)

      dut.io.operandA.poke("h12345678".U)
      dut.io.operandB.poke(0.U)
      dut.io.aluResult.expect("h12345678".U)
      dut.clock.step(1)

      // --- negative numbers (sign bit is replicated) ---
      dut.io.operandA.poke("h80000000".U)
      dut.io.operandB.poke(4.U)
      dut.io.aluResult.expect("hF8000000".U)
      dut.io.negative.expect(1.U)
      dut.clock.step(1)

      dut.io.operandA.poke(s32(-16))
      dut.io.operandB.poke(4.U)
      dut.io.aluResult.expect(s32(-1))
      dut.clock.step(1)

      dut.io.operandA.poke(s32(-8))
      dut.io.operandB.poke(2.U)
      dut.io.aluResult.expect(s32(-2))
      dut.clock.step(1)

      // shift by 31 of a negative number gives all ones
      dut.io.operandA.poke(s32(-1))
      dut.io.operandB.poke(31.U)
      dut.io.aluResult.expect(s32(-1))
      dut.clock.step(1)

      // shift by 0 of a negative number leaves it unchanged
      dut.io.operandA.poke(s32(-5))
      dut.io.operandB.poke(0.U)
      dut.io.aluResult.expect(s32(-5))
      dut.clock.step(1)
    }
  }
}

// Test SLT operation (signed)
class ALUSltTest extends AnyFlatSpec with ChiselScalatestTester {
  "ALU_Slt_Tester" should "test SLT operation" in {
    test(new ALU).withAnnotations(Seq(WriteVcdAnnotation)) { dut =>
      dut.clock.setTimeout(0)

      dut.io.operation.poke(ALUOp.SLT)

      // --- basic ---
      dut.io.operandA.poke(3.U)
      dut.io.operandB.poke(5.U)
      dut.io.aluResult.expect(1.U)
      dut.clock.step(1)

      dut.io.operandA.poke(5.U)
      dut.io.operandB.poke(3.U)
      dut.io.aluResult.expect(0.U)
      dut.clock.step(1)

      dut.io.operandA.poke(5.U)
      dut.io.operandB.poke(5.U)
      dut.io.aluResult.expect(0.U)
      dut.clock.step(1)

      // --- overflow cases (A - B overflows, sign bit alone would be wrong) ---
      dut.io.operandA.poke("h7FFFFFFF".U)
      dut.io.operandB.poke(s32(-1))
      dut.io.aluResult.expect(0.U)        // MAX < -1 is false
      dut.clock.step(1)

      dut.io.operandA.poke("h80000000".U)
      dut.io.operandB.poke(1.U)
      dut.io.aluResult.expect(1.U)        // MIN < 1 is true
      dut.clock.step(1)

      dut.io.operandA.poke(s32(-1))
      dut.io.operandB.poke("h7FFFFFFF".U)
      dut.io.aluResult.expect(1.U)        // -1 < MAX is true
      dut.clock.step(1)

      // --- negative numbers ---
      dut.io.operandA.poke(s32(-5))
      dut.io.operandB.poke(3.U)
      dut.io.aluResult.expect(1.U)
      dut.clock.step(1)

      dut.io.operandA.poke(3.U)
      dut.io.operandB.poke(s32(-5))
      dut.io.aluResult.expect(0.U)
      dut.clock.step(1)

      dut.io.operandA.poke(s32(-5))
      dut.io.operandB.poke(s32(-3))
      dut.io.aluResult.expect(1.U)
      dut.clock.step(1)

      dut.io.operandA.poke(s32(-3))
      dut.io.operandB.poke(s32(-5))
      dut.io.aluResult.expect(0.U)
      dut.clock.step(1)

      dut.io.operandA.poke(s32(-5))
      dut.io.operandB.poke(s32(-5))
      dut.io.aluResult.expect(0.U)
      dut.clock.step(1)
    }
  }
}

// Test SLTU operation (unsigned)
class ALUSltuTest extends AnyFlatSpec with ChiselScalatestTester {
  "ALU_Sltu_Tester" should "test SLTU operation" in {
    test(new ALU).withAnnotations(Seq(WriteVcdAnnotation)) { dut =>
      dut.clock.setTimeout(0)

      dut.io.operation.poke(ALUOp.SLTU)

      // --- basic ---
      dut.io.operandA.poke(3.U)
      dut.io.operandB.poke(5.U)
      dut.io.aluResult.expect(1.U)
      dut.clock.step(1)

      dut.io.operandA.poke(5.U)
      dut.io.operandB.poke(3.U)
      dut.io.aluResult.expect(0.U)
      dut.clock.step(1)

      dut.io.operandA.poke(5.U)
      dut.io.operandB.poke(5.U)
      dut.io.aluResult.expect(0.U)
      dut.clock.step(1)

      // --- large unsigned values (sign bit must NOT matter) ---
      dut.io.operandA.poke("hFFFFFFFF".U)
      dut.io.operandB.poke(1.U)
      dut.io.aluResult.expect(0.U)        // 4294967295 < 1 is false
      dut.clock.step(1)

      dut.io.operandA.poke(1.U)
      dut.io.operandB.poke("hFFFFFFFF".U)
      dut.io.aluResult.expect(1.U)
      dut.clock.step(1)

      dut.io.operandA.poke("h7FFFFFFF".U)
      dut.io.operandB.poke("h80000000".U)
      dut.io.aluResult.expect(1.U)
      dut.clock.step(1)

      // --- negative numbers (interpreted as big unsigned values) ---
      dut.io.operandA.poke(s32(-5))        // 0xFFFFFFFB
      dut.io.operandB.poke(3.U)
      dut.io.aluResult.expect(0.U)         // differs from SLT!
      dut.clock.step(1)

      dut.io.operandA.poke(3.U)
      dut.io.operandB.poke(s32(-5))
      dut.io.aluResult.expect(1.U)
      dut.clock.step(1)

      dut.io.operandA.poke(s32(-5))
      dut.io.operandB.poke(s32(-3))
      dut.io.aluResult.expect(1.U)         // 0xFFFFFFFB < 0xFFFFFFFD
      dut.clock.step(1)
    }
  }
}

// Test PASSB operation
class ALUPassBTest extends AnyFlatSpec with ChiselScalatestTester {
  "ALU_PassB_Tester" should "test PASSB operation" in {
    test(new ALU).withAnnotations(Seq(WriteVcdAnnotation)) { dut =>
      dut.clock.setTimeout(0)

      dut.io.operation.poke(ALUOp.PASSB)

      // --- basic (operandA must be ignored) ---
      dut.io.operandA.poke(123.U)
      dut.io.operandB.poke(42.U)
      dut.io.aluResult.expect(42.U)
      dut.io.negative.expect(0.U)
      dut.io.overflow.expect(0.U)
      dut.clock.step(1)

      dut.io.operandA.poke(5.U)
      dut.io.operandB.poke("hDEADBEEF".U)
      dut.io.aluResult.expect("hDEADBEEF".U)
      dut.io.negative.expect(1.U)
      dut.clock.step(1)

      // --- negative numbers ---
      dut.io.operandA.poke(0.U)
      dut.io.operandB.poke(s32(-7))
      dut.io.aluResult.expect(s32(-7))
      dut.io.negative.expect(1.U)
      dut.clock.step(1)
    }
  }
}