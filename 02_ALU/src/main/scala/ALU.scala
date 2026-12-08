// ADS I Class Project
// Assignment 02: Arithmetic Logic Unit and UVM Testbench
//
// Chair of Electronic Design Automation, RPTU University Kaiserslautern-Landau
// File created on 09/21/2025 by Tharindu Samarakoon (gug75kex@rptu.de)
// File updated on 10/29/2025 by Tobias Jauch (tobias.jauch@rptu.de)

package Assignment02

import chisel3._
import chisel3.util._
import chisel3.experimental.ChiselEnum

//ToDo: define ALUOp Enum
object ALUOp extends ChiselEnum {
  val ADD, SUB, AND, OR, XOR, SLL, SRL, SRA, SLT, SLTU, PASSB = Value
}

class ALU extends Module {

  
  
  val io = IO(new Bundle {
      val operandA  = Input(UInt(32.W))
      val operandB  = Input(UInt(32.W))
      val operation = Input(ALUOp())
      val aluResult = Output(UInt(32.W))

      val overflow = Output(UInt(1.W))
      val negative = Output(UInt(1.W))
  })

  //ToDo: implement ALU functionality according to the task specification
  io.aluResult := 0.U
  io.negative := io.aluResult(31)

  val overflow = Wire(UInt(1.W))
  overflow    := 0.U
  io.overflow := overflow

  switch (io.operation) {
      is(ALUOp.ADD) {
          val sum = io.operandA + io.operandB
          io.aluResult := sum

          overflow  := (io.operandA(31) === io.operandB(31)) && (sum(31) =/= io.operandA(31))
      }
      
      is (ALUOp.SUB) {
          val operB_2s_comp = ~io.operandB + 1.U
          val diff = io.operandA + operB_2s_comp

          io.aluResult := diff
          overflow  := (io.operandA(31) =/= io.operandB(31)) && (diff(31) =/= io.operandA(31))
      }

      is (ALUOp.AND) {
          io.aluResult := io.operandA & io.operandB
      }

      is (ALUOp.OR) {
          io.aluResult := io.operandA | io.operandB
      }

      is (ALUOp.XOR) {
          io.aluResult := io.operandA ^ io.operandB
      }

      is (ALUOp.SLL) {
          io.aluResult := io.operandA << io.operandB(4, 0)
      }

      is (ALUOp.SRL) {
          io.aluResult := io.operandA >> io.operandB(4, 0)
      }

      is (ALUOp.SRA) {
          val signBit = io.operandA(31)
          val shamt   = io.operandB(4, 0)

          val logical  = io.operandA >> shamt

          val topMask  = ~(~(0.U(32.W)) >> shamt)
          val signFill = Fill(32, signBit) & topMask

          io.aluResult := logical | signFill
      }

      is (ALUOp.SLT) {
          val operB_2s_comp = ~io.operandB + 1.U
          val substr = io.operandA + operB_2s_comp

          overflow := (io.operandA(31) =/= io.operandB(31)) && (substr(31) =/= io.operandA(31))
          
          io.aluResult := substr(31) ^ overflow
      }

      is (ALUOp.SLTU) {
          val substr = Cat(0.U(1.W), io.operandA) - Cat(0.U(1.W), io.operandB) // 33-bits substr
          io.aluResult := substr(32)
      }

      is (ALUOp.PASSB) {
          io.aluResult := io.operandB
      }
  }

}
