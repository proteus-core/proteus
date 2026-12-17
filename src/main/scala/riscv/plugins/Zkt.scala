package riscv.plugins

import riscv._
import spinal.core._

/** Zkt (data-independent execution latency): marks the instructions whose timing does not depend on
  * their operands (InstructionClass.safe).
  */
class Zkt extends Plugin[Pipeline] with ZktService {

  override def getImplementedExtensions = Seq(Extension("Zkt"))

  object Data {
    object ZKT_CT extends PipelineData(Bool())
  }

  override def setup(): Unit = {
    pipeline.service[DecoderService].configure { config =>
      config.addDefault(Data.ZKT_CT, False)
      val hasMul = pipeline.getImplementedExtensions.contains(Extension('M'))
      for (op <- InstructionClass.safe(hasMul)(pipeline.config)) {
        config.addDecoding(op, Map(Data.ZKT_CT -> True))
      }
    }
  }

  override def isDataIndependent(stage: Stage): Bool = {
    stage.output(Data.ZKT_CT)
  }
}
