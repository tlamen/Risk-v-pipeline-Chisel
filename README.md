# Projeto RISC-V em Chisel

Implementacao inicial de blocos modulares para uma CPU RISC-V RV32I usando Chisel (Scala).

## Requisitos

- Linux (testado em Ubuntu)
- Java 21
- sbt 1.12.8 ou compativel

Comandos uteis para conferir versoes:

```bash
java -version
sbt --version
```

## Estrutura atual

- `src/main/scala/riscv/elementosbasicos/RV32I.scala`: constantes de opcode, seletores de controle RV32I, códigos de causa de trap e modos de privilégio.
- `src/main/scala/riscv/elementosbasicos/Controller.scala`: decodificador/controlador combinacional para RV32I base de 3 etapas, com detecção de instrução ilegal e suporte para extensão A.
- `src/main/scala/riscv/elementosbasicos/ULA.scala`: ULA de 32 bits para operações aritméticas/lógicas RV32I, com extensão M.
- `src/main/scala/riscv/elementosbasicos/ImmGen.scala`: gerador de imediatos I/S/B/U/J.
- `src/main/scala/riscv/elementosbasicos/RegisterFile.scala`: banco de 32 registradores x 32 bits.
- `src/main/scala/riscv/elementosbasicos/Memorias.scala`: memória de instrução por palavra e memória de dados por byte.
- `src/main/scala/riscv/elementosbasicos/CSR.scala`: banco de CSRs de trap (M-mode e S-mode), com arbitragem de escrita e regras de Zicsr.
- `src/main/scala/riscv/pipeline/TrapController.scala`: controlador de traps síncronos desacoplado, combinacional, com prioridade trap > mret > sret.
- `src/main/scala/riscv/pipeline/Timer.scala`: Timer periférico com MMIO e geração de interrupção configurável (não utilizado no escopo atual).
- `src/main/scala/riscv/pipeline/ControllerP5.scala`: controlador combinacional para RV32I de 5 etapas, com a decodificação e a geração de sinais de controle.
- `src/main/scala/riscv/pipeline/Pipeline3.scala`: top-level do pipeline de 3 estágios (IF, ID, EX/MEM/WB), com forwarding, flush e load-use.
- `src/main/scala/riscv/pipeline/Pipeline5.scala`: top-level do pipeline de 5 estágios (IF, ID, EX, MEM, WB), com quatro caminhos de forwarding, load-use e stall de serialização de CSR.
- `src/main/scala/riscv/pipeline/GenerateVerilog.scala`: geração de Verilog para síntese (TrapController, Pipeline3, Pipeline5).
- `src/test/scala/riscv/`: testes com ScalaTest + chiseltest (49 casos organizados por módulo).
- `build.sbt`: dependências e configurações do build.

## Como rodar o projeto

Compile o codigo:

```bash
sbt compile
```

Rode todos os testes:

```bash
sbt test
```

# Guia de Síntese e Simulação com Yosys

Este guia descreve como gerar o Verilog a partir do Chisel e como rodá-lo no Yosys para a síntese dos pipelines. A instalação do Yosys é feita apenas para **Linux** (recomenda-se WSL no Windows).

---

## 1. Instalação do Yosys (Linux)

No Ubuntu/Debian:

```bash
sudo apt update
sudo apt install yosys
```
E verifique com

```bash
yosys -V
```

## 2. Gerar o Verilog a partir do Chisel

No diretório raiz do projeto (onde está o build.sbt), execute:

```bash
sbt "runMain riscv.pipeline.GenerateVerilog"
```

O comando compila o projeto e executa o GenerateVerilog, que instancia o TrapController, o Pipeline3 e o Pipeline5 e usa o ChiselStage para gerar o Verilog.

Os arquivos Verilog são gerados em generated/TrapController/, generated/Pipeline3/ e generated/Pipeline5/, com um arquivo .v por módulo (por exemplo, Pipeline3.v, Pipeline5.v, TrapController.v).

## 3. Rodar o Yosys
No diretório onde está o Verilog gerado (por exemplo, generated/Pipeline3/), execute:

```bash
yosys -p "read_verilog Pipeline3.v; synth -top Pipeline3; stat"
```

O comando lê o Verilog, sintetiza o design com o topo Pipeline3 e imprime as estatísticas (número de células lógicas por tipo e o total). Para o Pipeline5, substitua Pipeline3 por Pipeline5; para o TrapController isolado, use TrapController.v e -top TrapController.

Para salvar o relatório em arquivo:

```bash
yosys -p "read_verilog Pipeline3.v; synth -top Pipeline3; stat" > Pipeline3_yosys_stat.txt
```

3.1 Memória e uso de RAM
O Yosys não infere BRAM para as memórias do projeto: a DataMemory é sintetizada como lógica combinacional, o que gera ~24.000 células e domina o total. Isso é uma limitação da ferramenta, não do design, e está documentado na Seção 5.5.2 da monografia.

Para designs maiores (por exemplo, com a memória de 1024 palavras), a síntese pode consumir mais RAM do que o padrão. Para aumentar o limite de memória do Yosys, use a opção -m com o valor em MB (por exemplo, 4 GB):

```bash
yosys -m 4096 -p "read_verilog Pipeline3.v; synth -top Pipeline3; stat"
```

Se o processo ainda falhar por falta de memória, aumente o valor (por exemplo, -m 8192 para 8 GB) ou reduza o tamanho da memória no GenerateVerilog.scala (parâmetro memoryWords). Para a síntese com programa carregado, o memoryWords = 64 é suficiente para o programa de teste e mantém o custo sob controle.

## Escopo RV32I atual

- A ULA cobre as operações exigidas por `OP` e `OP-IMM`: `ADD`, `SUB`, `SLL`, `SLT`, `SLTU`, `XOR`, `SRL`, `SRA`, `OR`, `AND`, e as extensões `M` (multiplicação/divisão) e `A` (operações atômicas) no `Pipeline3`.
- O controlador reconhece os opcodes RV32I usados pelos pipelines: `LUI`, `AUIPC`, `JAL`, `JALR`, branches, loads, stores, `OP-IMM`, `OP` e as instruções de sistema (`ECALL`, `EBREAK`, `MRET`, `SRET`) e de acesso a CSRs (`CSRRW`, `CSRRS`, `CSRRC` e variantes imediatas).
- Loads/stores saem do controlador com tamanho (`byte`, `half`, `word`) e sinalização de extensão sem sinal para `LBU`/`LHU`. A `DataMemory` suporta `LB`, `LH`, `LW`, `LBU`, `LHU`, `SB`, `SH` e `SW` em memória byte-addressable.
- O controlador de traps cobre as três causas síncronas do escopo (`ECALL`, `EBREAK` e instrução ilegal) em M-mode, com os CSRs de trap (`mstatus`, `mtvec`, `mepc`, `mcause`, `mtval`, `mscratch`) e as regras de conformidade com Zicsr (leitura pura com `rs1 = x0`, escrita em CSR somente-leitura como ilegal).

## Pipelines e controlador de traps

O projeto implementa dois pipelines com organizações distintas, ambos integrados ao mesmo `TrapController` e ao mesmo banco de CSRs:

1. **`Pipeline3`** (três estágios: IF, ID, EX/MEM/WB), com forwarding do estágio final para o decode, flush em branch/jump e um registrador de writeback para o hazard de load-use.
2. **`Pipeline5`** (cinco estágios: IF, ID, EX, MEM, WB), com quatro caminhos de forwarding, tratamento de load-use e stall de serialização de CSR.

O `TrapController` é um módulo combinacional desacoplado do pipeline: ele recebe o evento já resolvido (causa, PC e valor auxiliar) e o sinal de `commit`, e devolve o redirecionamento de PC, a supressão de efeitos (`commit_suppress`) e os valores a serem gravados nos CSRs de trap. O ponto de `commit` é o estágio EX/MEM/WB no `Pipeline3` e o estágio MEM no `Pipeline5`. O banco de CSRs arbitra a escrita entre a CPU e o controlador, com prioridade para o controlador, e implementa as regras de Zicsr.

A validação é feita com `chiseltest` e `ScalaTest` (49 casos organizados por módulo). O escopo atual é M-only e cobre traps síncronos; interrupções assíncronas, S-mode e U-mode estão implementados no controlador e nos CSRs, mas não são exercitados pelos pipelines.

## Dependencias principais

- Scala `2.13.14`
- Chisel `3.6.1`
- chiseltest `0.6.1`
