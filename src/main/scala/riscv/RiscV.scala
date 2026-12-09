package riscv

import spinal.core._

object Opcodes {
  val ADD = M"0000000----------000-----0110011"
  val SUB = M"0100000----------000-----0110011"
  val SLT = M"0000000----------010-----0110011"
  val SLTU = M"0000000----------011-----0110011"
  val XOR = M"0000000----------100-----0110011"
  val OR = M"0000000----------110-----0110011"
  val AND = M"0000000----------111-----0110011"
  val ADDI = M"-----------------000-----0010011"
  val SLTI = M"-----------------010-----0010011"
  val SLTIU = M"-----------------011-----0010011"
  val XORI = M"-----------------100-----0010011"
  val ORI = M"-----------------110-----0010011"
  val ANDI = M"-----------------111-----0010011"
  val LUI = M"-------------------------0110111"
  val AUIPC = M"-------------------------0010111"

  val SLLI = M"0000000----------001-----0010011"
  val SRLI = M"0000000----------101-----0010011"
  val SRAI = M"0100000----------101-----0010011"
  val SLL = M"0000000----------001-----0110011"
  val SRL = M"0000000----------101-----0110011"
  val SRA = M"0100000----------101-----0110011"

  val JAL = M"-------------------------1101111"
  val JALR = M"-----------------000-----1100111"
  val BEQ = M"-----------------000-----1100011"
  val BNE = M"-----------------001-----1100011"
  val BLT = M"-----------------100-----1100011"
  val BGE = M"-----------------101-----1100011"
  val BLTU = M"-----------------110-----1100011"
  val BGEU = M"-----------------111-----1100011"

  val LB = M"-----------------000-----0000011"
  val LH = M"-----------------001-----0000011"
  val LW = M"-----------------010-----0000011"
  val LBU = M"-----------------100-----0000011"
  val LHU = M"-----------------101-----0000011"
  val SB = M"-----------------000-----0100011"
  val SH = M"-----------------001-----0100011"
  val SW = M"-----------------010-----0100011"

  val CSRRW = M"-----------------001-----1110011"
  val CSRRS = M"-----------------010-----1110011"
  val CSRRC = M"-----------------011-----1110011"
  val CSRRWI = M"-----------------101-----1110011"
  val CSRRSI = M"-----------------110-----1110011"
  val CSRRCI = M"-----------------111-----1110011"

  val ECALL = M"00000000000000000000000001110011"
  val EBREAK = M"00000000000100000000000001110011"
  val MRET = M"00110000001000000000000001110011"

  val MUL = M"0000001----------000-----0110011"
  val MULH = M"0000001----------001-----0110011"
  val MULHSU = M"0000001----------010-----0110011"
  val MULHU = M"0000001----------011-----0110011"
  val DIV = M"0000001----------100-----0110011"
  val DIVU = M"0000001----------101-----0110011"
  val REM = M"0000001----------110-----0110011"
  val REMU = M"0000001----------111-----0110011"

  val FENCE = M"0000-------------000-----0001111"

  val CZEROEQZ = M"0000111----------101-----0110011"
  val CZERONEZ = M"0000111----------111-----0110011"
}

object Opcodes64 {
  val ADDW = M"0000000----------000-----0111011"
  val SUBW = M"0100000----------000-----0111011"
  val ADDIW = M"-----------------000-----0011011"
  // the following three encodings are different for 64-bit (one extra immediate)
  val SLLI = M"000000-----------001-----0010011"
  val SRLI = M"000000-----------101-----0010011"
  val SRAI = M"010000-----------101-----0010011"
  val SLLIW = M"0000000----------001-----0011011"
  val SRLIW = M"0000000----------101-----0011011"
  val SRAIW = M"0100000----------101-----0011011"
  val SLLW = M"0000000----------001-----0111011"
  val SRLW = M"0000000----------101-----0111011"
  val SRAW = M"0100000----------101-----0111011"
  val LD = M"-----------------011-----0000011"
  val LWU = M"-----------------110-----0000011"
  val SD = M"-----------------011-----0100011"
  val MULW = M"0000001----------000-----0111011"
  val DIVW = M"0000001----------100-----0111011"
  val DIVUW = M"0000001----------101-----0111011"
  val REMW = M"0000001----------110-----0111011"
  val REMUW = M"0000001----------111-----0111011"
}

/** A single-letter extension (e.g. M, which has a bit in misa) or a multi-letter extension starting
  * with Z, S or X (e.g. Zkt, which has no misa bit)
  */
case class Extension(name: String) {
  assert(name.matches("[A-Z]|[ZSX][a-z0-9]+"), s"invalid extension name: $name")
}

object Extension {
  def apply(char: Char): Extension = Extension(char.toString)

  def apply(baseIsa: BaseIsa): Extension = Extension(baseIsa match {
    case BaseIsa.RV32E => 'E'
    case _ => 'I'
  })
}

/** The InstructionFormat is the format as specified in the RISC-V specs. This is only used by the
  * decoder to decide how to decode the immediate (since RSx and RD are always in the same position,
  * they can be decoded unconditionally).
  */
sealed trait InstructionFormat

object InstructionFormat {
  case object R extends InstructionFormat
  case object I extends InstructionFormat
  case object S extends InstructionFormat
  case object B extends InstructionFormat
  case object U extends InstructionFormat
  case object J extends InstructionFormat
}

/** Enum to specify the type of registers in InstructionType. New types can be added by calling
  * newElement(String) on the RegisterType object.
  */
object RegisterType extends SpinalEnum {
  val NONE, GPR = newElement()
}

/** The InstructionType is a combination of an InstructionFormat and a specification of the type of
  * each register. The type of register is mainly used to resolve data hazards correctly. E.g., we
  * don't want to forward FP register values to GPR registers (this could happen since the RSx and
  * RD pipeline registers are used for all register types).
  */
abstract class InstructionType(
    val format: InstructionFormat,
    val rs1Type: SpinalEnumElement[RegisterType.type],
    val rs2Type: SpinalEnumElement[RegisterType.type],
    val rdType: SpinalEnumElement[RegisterType.type]
)

object InstructionType {
  case object R
      extends InstructionType(
        InstructionFormat.R,
        RegisterType.GPR,
        RegisterType.GPR,
        RegisterType.GPR
      )
  case object I
      extends InstructionType(
        InstructionFormat.I,
        RegisterType.GPR,
        RegisterType.NONE,
        RegisterType.GPR
      )
  case object S
      extends InstructionType(
        InstructionFormat.S,
        RegisterType.GPR,
        RegisterType.GPR,
        RegisterType.NONE
      )
  case object B
      extends InstructionType(
        InstructionFormat.B,
        RegisterType.GPR,
        RegisterType.GPR,
        RegisterType.NONE
      )
  case object U
      extends InstructionType(
        InstructionFormat.U,
        RegisterType.NONE,
        RegisterType.NONE,
        RegisterType.GPR
      )
  case object J
      extends InstructionType(
        InstructionFormat.J,
        RegisterType.NONE,
        RegisterType.NONE,
        RegisterType.GPR
      )
}

abstract class TrapCause(val isInterrupt: Boolean, val code: Int, val mtval: UInt = null)
abstract class InterruptCause(code: Int) extends TrapCause(true, code)
abstract class ExceptionCause(code: Int, mtval: UInt = null) extends TrapCause(false, code, mtval)

object TrapCause {
  case object UserSoftwareInterrupt extends InterruptCause(0)
  case object SupervisorSoftwareInterrupt extends InterruptCause(1)
  case object MachineSoftwareInterrupt extends InterruptCause(3)
  case object UserTimerInterrupt extends InterruptCause(4)
  case object SupervisorTimerInterrupt extends InterruptCause(5)
  case object MachineTimerInterrupt extends InterruptCause(7)
  case object UserExternalInterrupt extends InterruptCause(8)
  case object SupervisorExternalInterrupt extends InterruptCause(9)
  case object MachineExternalInterrupt extends InterruptCause(11)

  case class InstructionAddressMisaligned(address: UInt) extends ExceptionCause(0, address)
  case class InstructionAccessFault(address: UInt) extends ExceptionCause(1, address)
  case class IllegalInstruction(ir: UInt) extends ExceptionCause(2, ir)
  case object Breakpoint extends ExceptionCause(3)
  case class LoadAddressMisaligned(address: UInt) extends ExceptionCause(4, address)
  case class LoadAccessFault(address: UInt) extends ExceptionCause(5, address)
  case class StoreAddressMisaligned(address: UInt) extends ExceptionCause(6, address)
  case class StoreAccessFault(address: UInt) extends ExceptionCause(7, address)
  case object EnvironmentCallFromUMode extends ExceptionCause(8)
  case object EnvironmentCallFromSMode extends ExceptionCause(9)
  case object EnvironmentCallFromMMode extends ExceptionCause(11)
  case class InstructionPageFault(address: UInt) extends ExceptionCause(12, address)
  case class LoadPageFault(address: UInt) extends ExceptionCause(13, address)
  case class StorePageFault(address: UInt) extends ExceptionCause(15, address)
}

/** Instructions that cannot leak their operands through a side channel: integer operations with
  * operand-independent timing, no memory access and no effect on control flow. ProSpeCT may execute
  * these speculatively on secret operands. This covers every Zkt (data-independent execution
  * latency) instruction that Proteus implements.
  */
object InstructionClass {
  private val safeBase = {
    import Opcodes._
    Seq(
      ADD,
      SUB,
      SLT,
      SLTU,
      XOR,
      OR,
      AND,
      ADDI,
      SLTI,
      SLTIU,
      XORI,
      ORI,
      ANDI,
      SLL,
      SRL,
      SRA,
      LUI,
      AUIPC,
      CZEROEQZ,
      CZERONEZ
    )
  }

  private val safe32 = {
    import Opcodes._
    Seq(SLLI, SRLI, SRAI)
  }

  private val safe64 = {
    import Opcodes64._
    Seq(SLLI, SRLI, SRAI, ADDW, SUBW, ADDIW, SLLW, SRLW, SRAW, SLLIW, SRLIW, SRAIW)
  }

  // the MulDiv multiplier takes a fixed number of cycles; division is excluded (early exit on 0)
  private val safeMul = {
    import Opcodes._
    Seq(MUL, MULH, MULHSU, MULHU)
  }

  def safe(hasMul: Boolean)(implicit config: Config): Seq[MaskedLiteral] = {
    val is64 = config.isa.xlen == 64
    val mul = if (!hasMul) Seq() else if (is64) safeMul :+ Opcodes64.MULW else safeMul
    safeBase ++ (if (is64) safe64 else safe32) ++ mul
  }
}
