# Command Format

Drawing commands for the GPU are written into a shared memory command buffer by the host
and read by the CommandProcessor [[../hardware/main/CommandProcessor.scala]]. Packets are
variable length, but always start with an opcode byte and are 4-byte aligned. Values are
little endian.

The host places packets in a command buffer in memory and tells the command processor
about them using two scratchpad registers, both byte addresses: Scratchpad0 is the
address of the next packet to process (advanced by the command processor) and
Scratchpad1 is the end of valid data (advanced by the host). The command processor
busy waits while they are equal.


 | opcode| Type               | Description                                     |
 |-------|--------------------|-------------------------------------------------|
 |   0   | NO_OP              | Does nothing, used to pad commands              |
 |   1   | TILE_WRITEBACK     | Write current color buffer to system memory     |
 |   2   | LOAD_SHADER_STATE  | Set up fragment shader                          |
 |   3   | HALT               | Ends current command program                    |
 |   4   | SET_TILE_OFFSET    | Before drawing command, sets up x and y offsets |
 |   5   | CLEAR_TILE         | Clear color and depth channels                  |
 |   6   | DRAW_TRIANGLES     | Render a list of triangles                      |

**LOAD_SHADER_STATE**

| word | value                             |
|------|-----------------------------------|
|  0   | Fragment shader address low       |
|  1   | Fragment shader address high      |
|  2   | Number of varyings                |

**TILE_WRITEBACK**

| word | value                             |
|------|-----------------------------------|
|  0   | Frame buffer address low          |
|  1   | Frame buffer address high         |
|  2   | Stride                            |

**SET_TILE_OFFSET**

| word | value                             |
|------|-----------------------------------|
|  0   | (offset x << 16) | offset_y       |


**DRAW_TRIANGLES**

| word | value                             |
|------|-----------------------------------|
|  0   | Number of triangles               |
|  N   | Vertex 1 VPM address              |
| N+1  | Vertex 2 VPM address              |
| N+2  | Vertex 3 VPM address              |


