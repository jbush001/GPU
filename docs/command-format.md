# Command Format

Drawing commands for the GPU are written to shared memory by the host and read by the
CommandProcessor [[../hardware/main/CommandProcessor.scala]]. Packets are variable
length and always start with an opcode byte. Packets are 8-byte aligned. Values
are little endian.

**In Progress**

 | opcode| payload                                                                              |
 |-------|--------------------------------------------------------------------------------------|
 |   0   | NO_OP. do nothing, load the next packet                                              |
 |   1   | FLUSH_TILE. Write to system memory                                                   |
 |   2   | LOAD_SHADER_STATE.                                                                   |
 |   3   | HALT. Ends current command program                                                   |
 |   4   | SET_TILE_OFFSET                                                                      |
 |   5   | CLEAR_TILE                                                                           |

LOAD_SHADER_STATE

| word | value                                                                |
|------|----------------------------------------------------------------------|
|  0   | Fragment shader address low                                          |
|  1   | Fragment shader address high                                         |
|  2   | Number of varyings                                                   |

FLUSH_TILE

| word | value                                                                |
|------|----------------------------------------------------------------------|
|  0   | Frame buffer address low                                             |
|  1   | Frame buffer address high                                            |
|  2   | Stride                                                               |

SET_TILE_OFFSET

| word | value                                                                |
|------|----------------------------------------------------------------------|
|  0   | (offset x << 16) | offset_y                                          |



The host places packets in a command buffer in memory and tells the command
processor about them using two scratchpad registers, both byte addresses:
Scratchpad0 is the address of the next packet to process (advanced by the
command processor) and Scratchpad1 is the end of valid data (advanced by the
host). The command processor busy waits while they are equal.
