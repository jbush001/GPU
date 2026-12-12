# Command Processor ISA Reference

## Overview

The Command Processor uses a small RISC core to read command buffers from
shared memory and coordinate GPU pipeline activity. It stores both
instructions and data in a single local SRAM, executing firmware uploaded
by the host via a dedicated write register mapped into the host address space.

## Instruction Format

All instructions are 32 bits wide and share a single encoding format: a 5-bit
opcode, three 3-bit register identifiers (addressing 8 general-purpose registers),
and an 18-bit signed immediate (imm). Register 0 (r0) is hardwired to zero. For
all instructions, imm is sign-extended to 32 bits.

All memory and control-flow addressing is word-addressed (32-bit words) rather
than byte-addressed, including the Program Counter (PC) and load/store targets.

```
 31                                 14 13 11 10  8 7   5 4       0
├─┴─┴─┴─┴─┴─┴─┴─┴─┴─┴─┴─┴─┴─┴─┴─┴─┴─┴─┼─┴─┴─┼─┴─┴─┼─┴─┴─┼─┴─┴─┴─┴─┤
│              imm (18)               │ rs1 │ rs0 │  rd │opcode(5)│
└─────────────────────────────────────┴─────┴─────┴─────┴─────────┘
```

## Instruction Opcodes

| Opc | Mnemonic            | Description                                            |
| --- | ------------------- | -------------------------------------------------------|
|  0  | AND rd, rs0, rs1    | Bitwise AND                                            |
|  1  | OR rd, rs0, rs1     | Bitwise OR                                             |
|  2  | XOR rd, rs0, rs1    | Bitwise XOR                                            |
|  3  | ADD rd, rs0, rs1    | Integer Addition                                       |
|  4  | SUB rd, rs0, rs1    | Integer Subtraction                                    |
|  5  | SLTU rd, rs0, rs1   | Set Less Than Unsigned `rd = rs0 < rs1`                |
|  6  | SLL rd, rs0, rs1    | Shift Left Logical<sup>1</sup>                         |
|  7  | SRL rd, rs0, rs1    | Shift Right Logical                                    |
|  8  | BEQ rs0, rs1, imm   | Branch if Equal: `if (rs0 == rs1) PC = imm`            |
|  9  | BNE rs0, rs1, imm   | Branch if Not Equal: `if (rs0 != rs1) PC = imm`        |
| 16  | ANDI rd, rs0, imm   | Bitwise AND immediate                                  |
| 17  | ORI rd, rs0, imm    | Bitwise OR immediate                                   |
| 18  | XORI rd, rs0, imm   | Bitwise XOR immediate                                  |
| 19  | ADDI rd, rs0, imm   | Integer Addition immediate                             |
| 20  | SUBI rd, rs0, imm   | Integer Subtraction immediate                          |
| 21  | SLTUI rd, rs0, imm  | Set Less Than Unsigned immediate                       |
| 22  | SLLI rd, rs0, imm   | Shift Left Logical immediate                           |
| 23  | SRLI rd, rs0, imm   | Shift Right Logical immediate                          |
| 26  | LW rd, imm(rs0)     | Load Word `rd = mem[rs0 + imm]`<sup>2</sup>            |
| 27  | SW rs1, imm(rs0)    | Store Word `mem[rs0 + imm] = rs1`                      |
| 28  | MOVEHI rd, rs0, imm | Move High Immediate `rd = (imm << 14) + (rs0 & 0x3fff)`|
| 31  | JALR rd, rs0, imm   | Jump and Link Register: `rd = PC + 1; PC = imm`        |

1. Shift instructions use only the low 5 bits of the shift amount and ignore upper bits.
2. `LW` has a 1-cycle load-use latency; one intervening instruction is required before
the loaded value is available. The assembler automatically inserts a `nop` when necessary.

**Execution notes:**
* Branches have no delay slots.
* Undefined opcodes do not raise a fault; behavior is undefined.
* Arithmetic shift right (`SRA`/`SRAI`) is not currently implemented.

Pseudo operations are instruction forms supported by the assembler, but
actually encoded as other instruction types.

| Pseudo op                  | Encoding                                             |
|----------------------------|------------------------------------------------------|
| nop                        | and r0, r0, r0                                       |
| move rd, rs                | addi rd, rs, 0                                       |
| clear rd                   | xor rd, rd, rd                                       |
| b target                   | beq r0, r0, target                                   |
| bz rs, target              | beq rs, r0, target                                   |
| bnz rs, target             | bne rs, r0, target                                   |
| loadi rd, <32-bit const>   | ori rd, r0, c & 0x3fff / movehi rd, rd, c >> 14      |
| jal rd, target             | jalr rd, r0, target                                  |

The assembler also supports shorthand addressing modes for `LW` and `SW` (since `imm`
is sign-extended, high MMIO addresses can be accessed directly using `R0` as the base):

    lw r2, label        ; Expands to: lw r2, <label addr>(r0)
    lw r2, 0xfffffe05   ; Constant MMIO address; expands to: lw r2, -0x1fb(r0)
    lw r2, label(r3)    ; Indexed table lookup; expands to: lw r2, <label addr>(r3)
    lw r2, 13(r3)       ; Fixed struct offset from base register

Static data can be allocated using two directives:

    foo: .word 0xabcd         ; reserves 1 word of value 0xabcd
    bar: .fill 23, 0x12345678 ; repeats 0x12345678 23 times

## Memory Map

Local SRAM is mapped starting at address 0 (the size is a configuration parameter,
but is on the order of a few k). After the host uploads the command program and
enables the command processor, it begins executing from address 0.

The processor communicates with the host and GPU control units via memory-mapped
control registers.

| Address  | R/W | Name               | Description                                           |
| -------- | --- | ------------------ | ----------------------------------------------------- |
| FFFFFE00 | W   | DMA_SRC_ADDR_L     | DMA source address (lower 32 bits)                    |
| FFFFFE01 | W   | DMA_SRC_ADDR_H     | DMA source address (upper 32 bits)                    |
| FFFFFE02 | W   | DMA_LENGTH         | Transfer length in 8-byte words minus one (triggers)  |
| FFFFFE03 | R   | DMA_STATUS         | Bit 0: `1` when next 32-bit word is ready             |
| FFFFFE04 | R   | DMA_DATA           | Next 32-bit word from DMA read FIFO                   |
| FFFFFE05 | R   | PIPELINE_STATUS    | Pipeline readiness flags (see below)                  |
| FFFFFE06 | R   | FENCE_COUNT        | Increments each time a fence (via SET_FENCE) completes|
| FFFFFE08 | RW  | SCRATCHPAD_0       | Host/CP shared communication register 0               |
| FFFFFE09 | RW  | SCRATCHPAD_1       | Host/CP shared communication register 1               |
| FFFFFE0A | RW  | SCRATCHPAD_2       | Host/CP shared communication register 2               |
| FFFFFE0B | RW  | SCRATCHPAD_3       | Host/CP shared communication register 3               |
| FFFFFF00 | W   | CLEAR_COLOR        | Color buffer clear value (ARGB)                       |
| FFFFFF01 | W   | CLEAR_DEPTH        | Depth buffer clear value (Float32)                    |
| FFFFFF02 | W   | TILE_WRITE_CFG     | Tile writeback configuration flags (see below)        |
| FFFFFF04 | W   | FRAG_SHADER_ADDR_L | Fragment shader base address (lower 32 bits)          |
| FFFFFF05 | W   | FRAG_SHADER_ADDR_H | Fragment shader base address (upper 32 bits)          |
| FFFFFF06 | W   | NUM_VARYINGS       | Number of varying inputs passed to fragment shader    |
| FFFFFF07 | W   | TILE_X_OFFS        | Current tile X offset                                 |
| FFFFFF08 | W   | TILE_Y_OFFS        | Current tile Y offset                                 |
| FFFFFF09 | W   | TILE_WRITE_ADDR_L  | Tile output memory address (lower 32 bits)            |
| FFFFFF0A | W   | TILE_WRITE_ADDR_H  | Tile output memory address (upper 32 bits)            |
| FFFFFF0B | W   | TILE_OUTPUT_STRIDE | Tile output stride (bytes between adjacent rows)      |
| FFFFFF0C | W   | TILE_WRITE_START   | Trigger tile writeback; sets flags (see below)        |
| FFFFFF0D | W   | TILE_CLEAR_START   | Trigger tile clear (color and depth)                  |
| FFFFFF0E | W   | VERTEX_PARAM_PUSH  | Push vertex parameter address to triangle setup       |
| FFFFFF0F | W   | SET_FENCE          | Attach fence flag to next submitted triangle          |
| FFFFFF20 | W   | VERTEX_ATTR_BASE   | Base of vertex attribute arrays (`0xffffff20`+)       |

### Bitfield Definitions

**`PIPELINE_STATUS`**
* Bit 0: Triangle setup ready
* Bit 1: Tile writeback complete

**`TILE_WRITE_CFG`**
* Bit 0: Enable depth write
* Bit 1: Enable depth test
* Bit 2: Enable alpha blending

**`TILE_WRITE_START`**
* Bits 1:0: Buffer select (`0` = color, `1` = depth)
* Bit 2: Enable clear after writeback

The Command Processor cannot access system memory directly via `LW`/`SW`,
but rather uses a DMA engine:

1. Write the 8-byte-aligned, 64-bit host source address to DMA_SRC_ADDR_L/H.
2. Write the transfer length DMA_LENGTH, encoded as the number of 8-byte
   bus transfers minus one (e.g., `0` transfers 8 bytes; `15` transfers
   128 bytes). Writing this register starts the transfer.
3. Poll bit 0 of the DMA_STATUS; it remains `0` until the next 32-bit word is
   ready.
4. Read 32-bit words from DMA_DATA (low word first), polling status before
   each read.

> **Constraint:** Firmware must drain all requested words from a DMA transfer
before initiating a new one.

## Design Notes

Because the Command Processor orchestrates coarse-grained work, such as tile
setup, shader state updates, and draw calls, its throughput requirements are
modest compared to downstream execution units, allowing a hundred cycles per
command packet without becoming a bottleneck. Using a programmable processor
instead of hard coded state machine logic provides more flexibility and
simplifies the hardware design.

The Command Processor's workload is relatively simple, so the primary design goal
is keeping the core lightweight and area-efficient. The initial implementation used
the RISC-V instruction set, but it was overkill and maintaining compatibility left
significant area optimizations on the table. Modifying it lost standard toolchain
compatibility anyway, removing any benefits of sticking with RISC-V.

One of the biggest consumers of area was the register file and its associated
muxes. Reducing from 32 registers to 8 cut this significantly. This in turn
reduced the register fields to 3 bits, allowing the immediate field to expand
to 18 bits. Because the processor runs out of kilobytes of internal SRAM and
accesses system memory via programmed DMA, an 18-bit immediate is wide enough
to address the entire local memory space. This eliminated the need for
PC-relative branches or register-offset address generation for static data.
As a result, every instruction fits cleanly into a single, fixed format
substantially simplifying the decoder.

Given the tiny 8-register file, dedicating a slot to a hardwired zero register
(r0) initially seemed wasteful. However, after experimenting without one, adding
r0 back turned out to be a clear net win: it allowed eliminating several
redundant instructions (like dedicated moves and zero-comparison branches)
while actually reducing register pressure, since common idioms no longer
needed to tie up a general-purpose register just to hold zero.
