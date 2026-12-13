package riscv.pipeline

object Programs {
  // ============================================================
  // Encoders (copiados do Pipeline5Spec)
  // ============================================================
  private def addi(rd: Int, rs1: Int, imm: Int): Long =
    ((imm & 0xfff).toLong << 20) |
      ((rs1 & 0x1f).toLong << 15) |
      (0x0L << 12) |
      ((rd & 0x1f).toLong << 7) |
      0x13L

  private def add(rd: Int, rs1: Int, rs2: Int): Long =
    (0x00L << 25) |
      ((rs2 & 0x1f).toLong << 20) |
      ((rs1 & 0x1f).toLong << 15) |
      (0x0L << 12) |
      ((rd & 0x1f).toLong << 7) |
      0x33L

  private def lui(rd: Int, imm20: Int): Long =
    ((imm20 & 0xfffff).toLong << 12) | ((rd & 0x1f).toLong << 7) | 0x37L

  private def beq(rs1: Int, rs2: Int, imm: Int): Long = {
    val e = imm & 0x1fff
    (((e >> 12) & 0x1).toLong << 31) |
      (((e >> 5) & 0x3f).toLong << 25) |
      ((rs2 & 0x1f).toLong << 20) |
      ((rs1 & 0x1f).toLong << 15) |
      (0x0L << 12) |
      (((e >> 1) & 0xf).toLong << 8) |
      (((e >> 11) & 0x1).toLong << 7) |
      0x63L
  }

  private def jal(rd: Int, imm: Int): Long = {
    val e = imm & 0x1fffff
    (((e >> 20) & 0x1).toLong << 31) |
      (((e >> 1) & 0x3ff).toLong << 21) |
      (((e >> 11) & 0x1).toLong << 20) |
      (((e >> 12) & 0xff).toLong << 12) |
      ((rd & 0x1f).toLong << 7) |
      0x6fL
  }

  private val ECALL = 0x00000073L
  private val EBREAK = 0x00100073L
  private val MRET = 0x30200073L

  private def csrrw(rd: Int, csr: Int, rs1: Int): Long =
    ((csr & 0xfff).toLong << 20) |
      ((rs1 & 0x1f).toLong << 15) |
      (0x1L << 12) |
      ((rd & 0x1f).toLong << 7) |
      0x73L

  private def csrrs(rd: Int, csr: Int, rs1: Int): Long =
    ((csr & 0xfff).toLong << 20) |
      ((rs1 & 0x1f).toLong << 15) |
      (0x2L << 12) |
      ((rd & 0x1f).toLong << 7) |
      0x73L

  /** Store word: sw rs2, imm(rs1)  — opcode 0x23, funct3 010 */
  private def sw(rs2: Int, rs1: Int, imm: Int): Long = {
    val e = imm & 0xfff
    val imm11_5 = (e >> 5) & 0x7f
    val imm4_0 = e & 0x1f
    (imm11_5.toLong << 25) |
      ((rs2 & 0x1f).toLong << 20) |
      ((rs1 & 0x1f).toLong << 15) |
      (0x2L << 12) |
      (imm4_0.toLong << 7) |
      0x23L
  }

  /** Load word: lw rd, imm(rs1)  — opcode 0x03, funct3 010 */
  private def lw(rd: Int, rs1: Int, imm: Int): Long = {
    ((imm & 0xfff).toLong << 20) |
      ((rs1 & 0x1f).toLong << 15) |
      (0x2L << 12) |
      ((rd & 0x1f).toLong << 7) |
      0x03L
  }

  // ============================================================
  // Programa de "síntese": exercita todos os caminhos do pipeline
  // sem causar trap, para que o Vivado não pode a lógica de trap.
  // ============================================================
  val synthesisProgram: Seq[Long] = Seq(
    addi(1, 0, 5),          // 0x00: x1 = 5
    addi(2, 0, 3),          // 0x04: x2 = 3
    add(3, 1, 2),           // 0x08: x3 = 8 (forwarding)
    sw(3, 0, 0x100),        // 0x0C: mem[0x100] = 8
    lw(4, 0, 0x100),        // 0x10: x4 = 8 (load-use hazard)
    add(5, 4, 1),           // 0x14: x5 = 13 (forwarding do load)
    beq(1, 2, 8),           // 0x18: branch (não tomado)
    addi(6, 0, 42),         // 0x1C
    csrrw(0, 0x305, 1),     // 0x20: mtvec = 5 (CSR write)
    csrrs(7, 0x305, 0),     // 0x24: x7 = mtvec (CSR read)
    jal(0, 0x10),           // 0x28: jump
    addi(8, 0, 99),         // 0x2C (descartado)
    addi(9, 0, 7),          // 0x30 (alvo do jump)
    addi(10, 0, 0),          // 0x34: nop
    jal(0, 0),              // loop infinito no final
    ECALL,                  // 0x38: trap (inalcançável, mas presente na memória)
    EBREAK,                 // 0x3C: trap
    0x00000000L             // 0x40: instrução ilegal
  )
}