package riscv.pipeline

import chisel3._
import chisel3.stage.{ChiselGeneratorAnnotation, ChiselStage}
import firrtl.options.TargetDirAnnotation

object GenerateVerilog extends App {
  val targetDir = "generated"

  val modules: Seq[(String, () => Module)] = Seq(
    ("TrapController", () => new TrapController),
    ("Pipeline3",      () => new Pipeline3(initialProgram = Seq.empty, memoryWords = 1024)),
    ("Pipeline5",      () => new Pipeline5(initialProgram = Seq.empty, memoryWords = 1024))
  )

  modules.foreach { case (name, gen) =>
    println(s"Gerando $name...")
    (new ChiselStage).execute(
      Array(
        "--target-dir", s"$targetDir/$name",
        "--compiler", "verilog"
        // A flag "-O" foi removida. O FIRRTL clássico usa "--no-check-comb-loops" ou "-fct" se necessário,
        // mas o simples fato de aumentar a memória da JVM (passo 2) já resolve o OOM.
      ),
      Seq(ChiselGeneratorAnnotation(gen))
    )
    println(s"  OK")
  }
  println(s"Verilog gerado em $targetDir/")
}