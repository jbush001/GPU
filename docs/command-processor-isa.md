# Command Processor ISA Reference

## Overview

The Command Processor contains a small RISC core which reads command buffers
from shared memory and coordinates activity across the GPU pipeline units.
It stores instructions and data in a small unified local SRAM. It runs a
command program uploaded from the host via a dedicated write port.

## Instruction Format

All instructions are 32 bits and are encoded in a single format: three 3-bit
register identifiers (supporting 8 general purpose registers), an 18-bit signed
immediate, and a 5-bit opcode. Register 0 is hard-wired to always be zero.
The `imm` field is sign extended to 32-bits for all instruction forms.

All addressing is word (not byte) oriented, including PC addresses, and
load/store addresses.

```
 31                                 14 13 11 10  8 7   5 4       0
├─┴─┴─┴─┴─┴─┴─┴─┴─┴─┴─┴─┴─┴─┴─┴─┴─┴─┴─┼─┴─┴─┼─┴─┴─┼─┴─┴─┼─┴─┴─┴─┴─┤
│              imm (18)               │ rs1 │ rs0 │  rd │opcode(5)│
└─────────────────────────────────────┴─────┴─────┴─────┴─────────┘
```

## Instruction Opcodes

Undefined opcodes currently do not raise a fault.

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
| 31  | JALR rd, rs0, imm   | Jump and Link Register: `rd = PC + 1; PC = rs0 + imm`  |

1. All shifts use only the low 5 bits of the shift amount and ignore higher bits.
2. Load requires one intervening instruction cycle before the result is available.
The assembler will automatically insert a nop where needed.

There are no branch delay slots.

There is no arithmetic shift right instruction currently.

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

Additionally, there are a number of variants of load/store instruction forms:

    lw r2, label      ; Converts to lw r2, r0, <label addr>
    lw r2, 0x1234     ; Constant address, for MMIO. Converts to lw r2, r0, 0x1234
    lw r2, label(r3)  ; Enables table lookup, converts to lw r2, r3, <label addr>
    lw r2, 13(r3)     ; Fixed access from a register, for structure element access

Data can be reserved in the assembler using two directives (usually paired with a label)

    foo: .word 0xabcd     ; reserves 1 word of value 0xabcd
    bar: .fill 23, 0x12345678 ; repeats 0x12345678 23 times

## Memory-Mapped Control Registers

The processor communicates with the host and GPU control units via memory-mapped
control registers.

| Address  | R/W | Description                                                      |
| -------- | --- | ---------------------------------------------------------------- |
| fffffe00 |  w  | DMA source address (Lower 32-bits)                               |
| fffffe01 |  w  | DMA source address (Upper 32-bits)                               |
| fffffe02 |  w  | DMA length in 8-byte transfers minus one                         |
| fffffe03 |  r  | DMA status                                                       |
| fffffe04 |  r  | DMA data                                                         |
| fffffe05 |  r  | Pipeline status flags<sup>1</sup>                                |
| fffffe06 |  r  | Fence counter                                                    |
| fffffe08 | rw  | Scratchpad 0<sup>2</sup>                                         |
| fffffe09 | rw  | Scratchpad 1                                                     |
| fffffe0a | rw  | Scratchpad 2                                                     |
| fffffe0b | rw  | Scratchpad 3                                                     |
| ffffff00 |  w  | Value to write to color buffer on clear (ARGB)                   |
| ffffff01 |  w  | Value to write to depth buffer on clear (Float32)                |
| ffffff02 |  w  | Configuration flags for tile writing<sup>3</sup>                 |
| ffffff04 |  w  | Fragment shader base address (Low)                               |
| ffffff05 |  w  | Fragment shader base address (High)                              |
| ffffff06 |  w  | Number of varying variables passed to fragment shader            |
| ffffff07 |  w  | X offset for the current tile                                    |
| ffffff08 |  w  | Y offset for the current tile                                    |
| ffffff09 |  w  | Tile output memory address (Low)                                 |
| ffffff0a |  w  | Tile output memory address (High)                                |
| ffffff0b |  w  | Tile output stride: bytes between the start of two adjacent rows |
| ffffff0c |  w  | Trigger register to begin writing tile<sup>4</sup>               |
| ffffff0d |  w  | Trigger register to begin clearing tile (both depth + color)     |
| ffffff0e |  w  | Push vertex parameter memory address to triangle setup           |
| ffffff0f |  w  | Set fence flag on next triangle                                  |
| ffffff20 |  w  | Start of attribute arrays...                                     |

1. Pipeline status flags:

    | bit | meaning                               |
    |-----|---------------------------------------|
    |  0  | Triangle setup ready                  |
    |  1  | Tile writeback complete               |

2. Scratchpad registers are accessible both from the host and command processor and
   are used for communication.
3. Tile configuration flags

    | bit | meaning                               |
    |-----|---------------------------------------|
    |  0  | Enable depth write                    |
    |  1  | Enable depth check                    |
    |  2  | Enable alpha blending                 |

4. Tile writeback flags

    | bit | meaning                               |
    |-----|---------------------------------------|
    | 0-1 | Buffer select (0 = color, 1 = depth)  |
    |  2  | Enable clear                          |

The command processor can't access system memory directly, but rather uses a DMA engine.
To initiate a DMA transfer, the firmware writes the 64-bit host memory source address
into the source address low/high registers, followed by the transfer length in 8-byte
bus transfers minus one. For example, write 0 for 8 bytes, or 15 for 128 bytes. The
source address must be 8-byte aligned. Writing the DMA length starts the transfer.
Bit 0 of the DmaStatus register will be zero until the next 32-bit word is available.
The processor reads each 8-byte transfer as two 32-bit words, low address first, waiting
for data availability before each read.

It is illegal for the processor to start another DMA transfer until it has
fully read all words that were requested.

## Design Notes

Because the Command Processor orchestrates coarse-grained work, such as tile
setup, shader state updates, and draw calls, its throughput requirements are
modest compared to downstream execution units, allowing a hundred cycles per
command packet without becoming a bottleneck. Using a programmable processor
instead of hard coded state machine logic provides more flexibility and
simplifies the hardware design.

The Command Processor's workload is relatively simple, so the primary design goal
is keeping the core lightweight and area-efficient. The initial implementation was
based on the RISC-V instruction set, but it was overkill and maintaining
compatibility left significant area optimizations on the table. Modifying it
lost standard toolchain compatibility anyway, removing any benefits of sticking
with RISC-V.

One of the biggest consumers of area was the register file and its associated
muxes. Reducing from 32 registers to 8 cut this significantly. This in turn
reduced the register fields to 3 bits, saving 6 bits total for 3 operands,
and allowing the immediate field to expand to 18 bits. Because the processor
runs out of kilobytes of internal SRAM and accesses system memory via
programmed DMA, an 18-bit immediate is wide enough to address the entire
local memory space. This eliminated the need for PC-relative branches or
register-offset address generation for static data. As a result, every
instruction fits cleanly into a single, fixed format substantially simplifying
the decoder.

Given the tiny 8-register file, dedicating a slot to a hardwired zero register
(r0) initially felt wasteful. However, after experimenting without one, adding
r0 back turned out to be a clear net win: it allowed eliminating several
redundant instructions (like dedicated moves and zero-comparison branches)
while actually reducing register pressure, since common idioms no longer
needed to tie up a general-purpose register just to hold zero.
