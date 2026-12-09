;
;   Copyright 2026 Jeff Bush
;
;   Licensed under the Apache License, Version 2.0 (the "License");
;   you may not use this file except in compliance with the License.
;   You may obtain a copy of the License at
;
;       http://www.apache.org/licenses/LICENSE-2.0
;
;   Unless required by applicable law or agreed to in writing, software
;   distributed under the License is distributed on an "AS IS" BASIS,
;   WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
;   See the License for the specific language governing permissions and
;   limitations under the License.
;


; This runs on the command processor during RenderTests, but serves as a
; template for the real command program.
;
; Scratchpad0 an Scratchpad1 denote the beginning and end of the command buffer.
; When they are equal, the buffer is empty and this program busy waits.
;
; The following registers are dedicated:
;
;   r6  Stack pointer
;   r7  Return address
;

;-------------------------------------------------------------------------------
; Constants
;-------------------------------------------------------------------------------

.define DMA_ADDR_LOW            0xfffffe00
.define DMA_ADDR_HIGH           0xfffffe01
.define DMA_LENGTH              0xfffffe02
.define DMA_STATUS              0xfffffe03
.define DMA_DATA                0xfffffe04
.define PIPELINE_FLAGS          0xfffffe05
.define FENCE_COUNTER           0xfffffe06
.define SCRATCHPAD_0            0xfffffe08
.define SCRATCHPAD_1            0xfffffe09
.define FRAG_SHADER_L           0xffffff04
.define FRAG_SHADER_H           0xffffff05
.define NUM_VARYINGS            0xffffff06
.define TILE_OFFSET_X           0xffffff07
.define TILE_OFFSET_Y           0xffffff08
.define TILE_WRITEBACK_ADDR_L   0xffffff09
.define TILE_WRITEBACK_ADDR_H   0xffffff0a
.define TILE_WRITEBACK_STRIDE   0xffffff0b
.define TILE_WRITEBACK_START    0xffffff0c
.define TILE_CLEAR_START        0xffffff0d
.define VERTEX_VPM_ADDR         0xffffff0e
.define FENCE                   0xffffff0f

; PIPELINE_FLAGS bit fields
.define PF_TRI_SETUP_RDY    1
.define PF_TILE_WR_DONE     2

.define MAX_CMD 7 ; One plus the highest command code

;-------------------------------------------------------------------------------
; Main command loop
;-------------------------------------------------------------------------------

_start:             loadi   r6, 1024                 ; Load stack pointer

idle_wait:          lw      r2, SCRATCHPAD_0         ; Beginning of ring
                    lw      r3, SCRATCHPAD_1         ; End of ring
                    beq     r2, r3, idle_wait        ; Buffer empty, wait

                    sw      r0, halted               ; Clear halted flag

                    sw      r2, DMA_ADDR_LOW         ; Store DMA base
                    sub     r5, r3, r2               ; Get command buf size (bytes)
                    srli    r5, r5, 3                ; Divide by 8 to convert to 64-bit transfers
                    subi    r5, r5, 1                ; Subtract 1
                    sw      r5, DMA_LENGTH           ; Store DMA length, start transfer

cmd_loop:           lw      r5, halted               ; Read halted flag
                    bnz     r5, idle_wait            ; Done for now

                    jal     r7, get_next_word        ; Read command header

; Dispatch on packet type (first byte of header)
                    andi    r4, r1, 255              ; Mask off type byte
                    sltui   r1, r4, MAX_CMD          ; Check if type out of bounds
                    bz      r1, cmd_loop             ; Is out of bounds, skip
                    lw      r1, command_table(r4)    ; Get subroutine address from table
                    jalr    r0, r1                   ; Jump to handler

command_table:      .word   no_op
                    .word   tile_writeback
                    .word   load_shader_state
                    .word   halt
                    .word   set_tile_offset
                    .word   clear_tile
                    .word   draw_triangles

;-------------------------------------------------------------------------------
; Read the next 32-bit word from the DMA FIFO, blocking until available.
;
; Out:      r1  Next command word
;-------------------------------------------------------------------------------

get_next_word:      lw      r1, DMA_STATUS           ; DMA status
                    bz      r1, get_next_word        ; wait until available
                    lw      r1, DMA_DATA
                    jalr    r7, r7

;-------------------------------------------------------------------------------
; No-op command, does nothing but pads out packets to DMA boundary.
;-------------------------------------------------------------------------------

no_op:              b       cmd_loop

;-------------------------------------------------------------------------------
; Write the color tile buffer to memory
;-------------------------------------------------------------------------------

tile_writeback:     subi    r6, r6, 1
                    sw      r7, (r6)                 ; Push return address on stack

                    jal     r7, get_next_word
                    sw      r1, TILE_WRITEBACK_ADDR_L
                    jal     r7, get_next_word
                    sw      r1, TILE_WRITEBACK_ADDR_H
                    jal     r7, get_next_word
                    sw      r1, TILE_WRITEBACK_STRIDE
                    loadi   r2, 4                    ; Select color buffer and clear
                    sw      r2, TILE_WRITEBACK_START
wait_writeback:     lw      r2, PIPELINE_FLAGS       ; Pipeline flags
                    andi    r2, r2, PF_TILE_WR_DONE  ; Bit 1 is tile writer done
                    bz      r2, wait_writeback
                    lw      r7, (r6)                 ; Pop return address from stack
                    addi    r6, r6, 1
                    b       cmd_loop

;-------------------------------------------------------------------------------
; Load fragment shader address and varying count.
;-------------------------------------------------------------------------------

load_shader_state:  subi    r6, r6, 1
                    sw      r7, (r6)                 ; Push return address on stack
                    jal     r7, get_next_word
                    sw      r1, FRAG_SHADER_L
                    jal     r7, get_next_word
                    sw      r1, FRAG_SHADER_H
                    jal     r7, get_next_word
                    sw      r1, NUM_VARYINGS
                    lw      r7, (r6)                 ; Pop return address from stack
                    addi    r6, r6, 1
                    b       cmd_loop

;-------------------------------------------------------------------------------
; Hit end of command list, stop reading new ones until next submission.
;-------------------------------------------------------------------------------

halt:               loadi   r1, 1
                    sw      r1, halted               ; Set halted flag
                    lw      r2, SCRATCHPAD_1         ; End of ring
                    sw      r2, SCRATCHPAD_0         ; Beginning of ring
                    jalr    r0, r7
                    b       cmd_loop

;-------------------------------------------------------------------------------
; Configure the top left corner of the next tile to render relative to the
; framebuffer.
;-------------------------------------------------------------------------------

set_tile_offset:    subi    r6, r6, 1
                    sw      r7, (r6)                 ; Push return address on stack

                    jal     r7, get_next_word
                    srli    r2, r1, 16
                    sw      r2, TILE_OFFSET_X
                    andi    r2, r1, 0xffff
                    sw      r2, TILE_OFFSET_Y
                    lw      r7, (r6)                 ; Pop return address from stack

                    addi    r6, r6, 1
                    b       cmd_loop

;-------------------------------------------------------------------------------
; Clear depth and color buffers before first render
;-------------------------------------------------------------------------------

clear_tile:         sw      r0, TILE_CLEAR_START
wait_clear:         lw      r2, PIPELINE_FLAGS       ; Pipeline flags
                    andi    r2, r2, PF_TILE_WR_DONE  ; Bit 1 is tile writer done
                    bz      r2, wait_clear
                    b       cmd_loop

;-------------------------------------------------------------------------------
; Submit vertices to render.
; This is currently a placeholder, because there isn't a vertex fetcher or
; shader, it submits pre-shaded vertex parameter memory addresses directly.
;-------------------------------------------------------------------------------

draw_triangles:     subi    r6, r6, 1
                    sw      r7, (r6)                 ; Push return address on stack

                    lw      r4, FENCE_COUNTER        ; Stash the last fence count
                    jal     r7, get_next_word        ; Get triangle count
                    move    r5, r1                   ; r5 will maintain the count for the rest of this
triangle_loop:      lw      r1, PIPELINE_FLAGS       ; Pipeline flags
                    andi    r1, r1, PF_TRI_SETUP_RDY ; Bit 1 is triangle setup ready
                    bz      r1, triangle_loop        ; Not ready so wait

                    xori    r1, r5, 1                ; Is this the last triangle?
                    bnz     r1, push_verts
                    loadi   r1, 1
                    sw      r1, FENCE                ; Set the fence flag
push_verts:         jal     r7, get_next_word        ; Grab vertex 1 address
                    sw      r1, VERTEX_VPM_ADDR      ; Push to triangle setup
                    jal     r7, get_next_word        ; Repeat 3 times...
                    sw      r1, VERTEX_VPM_ADDR
                    jal     r7, get_next_word
                    sw      r1, VERTEX_VPM_ADDR
                    subi    r5, r5, 1                ; Decrement triangle count
                    bnz     r5, triangle_loop        ; Keep pushing if triangles left

wait_fence:         lw      r1, FENCE_COUNTER        ; Read current fence count
                    beq     r1, r4, wait_fence       ; Wait if not received

                    lw      r7, (r6)                 ; Pop return address from stack
                    addi    r6, r6, 1
                    b       cmd_loop

;-------------------------------------------------------------------------------
; Data
;-------------------------------------------------------------------------------

halted:             .word   0
