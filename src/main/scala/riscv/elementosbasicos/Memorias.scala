package riscv.elementosbasicos

import chisel3._
import chisel3.util._
import chisel3.util.experimental.loadMemoryFromFileInline

/** Memoria de instrucoes somente leitura.
  *
  * O endereco chega em bytes, mas cada instrucao tem 4 bytes. Por isso os bits
  * 1 e 0 sao ignorados para converter endereco de byte em indice de palavra.
  */
class InstructionMemory(
    depthWords: Int = 1024,
    initialData: Seq[Long] = Seq.empty,
    programFile: String = ""
) extends Module {
  require(depthWords > 0, "depthWords deve ser maior que zero")
  require(
    initialData.isEmpty || programFile.isEmpty,
    "use initialData para testes Chisel ou programFile para simulacao Verilog, nao ambos"
  )

  val io = IO(new Bundle {
    val address = Input(UInt(32.W))
    val readData = Output(UInt(32.W))
  })

  private val wordIndex = io.address(log2Ceil(depthWords) + 1, 2)

  // Utiliza Mem (assíncrono, latência zero) para manter a compatibilidade
  // com a lógica atual dos Pipelines 3 e 5.
  val mem = Mem(depthWords, UInt(32.W))

  if (programFile.nonEmpty) {
    loadMemoryFromFileInline(mem, programFile)
  } else if (initialData.nonEmpty) {
    val program = initialData.padTo(depthWords, 0L)
    val initVec = VecInit(program.map(_.U(32.W)))
    for (i <- 0 until depthWords) {
      mem.write(i.U, initVec(i))
    }
  }
  // Se initialData for vazio, a memória simplesmente não é inicializada aqui.
  // O Verilog gerado terá a memória, e o Yosys lidará com ela (geralmente como BRAM).
  // Isso evita a expansão combinacional de 1024 zeros que causava o OOM.

  io.readData := mem(wordIndex)
}

// A DataMemory permanece EXATAMENTE como estava no seu código original
class DataMemory(depthWords: Int = 1024) extends Module {
  require(depthWords > 0, "depthWords deve ser maior que zero")

  private val depthBytes = depthWords * 4
  private val addrBits = log2Ceil(depthBytes)

  val io = IO(new Bundle {
    val address = Input(UInt(32.W))
    val writeData = Input(UInt(32.W))
    val writeEnable = Input(Bool())
    val memSize = Input(UInt(2.W))
    val unsignedLoad = Input(Bool())
    val readData = Output(UInt(32.W))
  })

  import RV32I.MemorySize

  private val mem = RegInit(VecInit(Seq.fill(depthBytes)(0.U(8.W))))
  private val byteAddress = io.address(addrBits - 1, 0)

  private val byte = mem(byteAddress)
  private val half = Cat(mem(byteAddress + 1.U), mem(byteAddress))
  private val word = Cat(
    mem(byteAddress + 3.U),
    mem(byteAddress + 2.U),
    mem(byteAddress + 1.U),
    mem(byteAddress)
  )

  private val byteExtended = Mux(
    io.unsignedLoad,
    Cat(0.U(24.W), byte),
    Cat(Fill(24, byte(7)), byte)
  )

  private val halfExtended = Mux(
    io.unsignedLoad,
    Cat(0.U(16.W), half),
    Cat(Fill(16, half(15)), half)
  )

  io.readData := MuxLookup(
    io.memSize,
    word
  )(
    Seq(
      MemorySize.BYTE -> byteExtended,
      MemorySize.HALF -> halfExtended,
      MemorySize.WORD -> word
    )
  )

  when(io.writeEnable) {
    switch(io.memSize) {
      is(MemorySize.BYTE) {
        mem(byteAddress) := io.writeData(7, 0)
      }

      is(MemorySize.HALF) {
        mem(byteAddress) := io.writeData(7, 0)
        mem(byteAddress + 1.U) := io.writeData(15, 8)
      }

      is(MemorySize.WORD) {
        mem(byteAddress) := io.writeData(7, 0)
        mem(byteAddress + 1.U) := io.writeData(15, 8)
        mem(byteAddress + 2.U) := io.writeData(23, 16)
        mem(byteAddress + 3.U) := io.writeData(31, 24)
      }
    }
  }
}