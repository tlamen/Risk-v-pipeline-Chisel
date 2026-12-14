package riscv.pipeline

import chisel3._
import chisel3.stage.{ChiselGeneratorAnnotation, ChiselStage}
import firrtl.options.TargetDirAnnotation

object GenerateVerilog extends App {
  val targetDir = "generated"
  val program = Programs.synthesisProgram  // <-- programa de síntese

  val modules: Seq[(String, () => Module)] = Seq(
    ("TrapController", () => new TrapController),
    ("Pipeline3",      () => new Pipeline3(initialProgram = program, memoryWords = 64)),
    ("Pipeline5",      () => new Pipeline5(initialProgram = program, memoryWords = 64))
  )

  modules.foreach { case (name, gen) =>
    println(s"Gerando $name...")
    (new ChiselStage).execute(
      Array(
        "--target-dir", s"$targetDir/$name",
        "--compiler", "verilog"
      ),
      Seq(ChiselGeneratorAnnotation(gen))
    )
    println(s"  OK")
  }
  println(s"Verilog gerado em $targetDir/")
}
