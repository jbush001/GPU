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


; This program runs on the CommandProcessor and is used by the render tests
; Scratchpad0 an Scratchpad1 denote the beginning and end of the command buffer.
; When they are equal, the buffer is empty and this program busy waits.
;
; The following registers are dedicated:
;
;   r1  Control registers base address (0xfffffe00)
;   r6  Stack pointer
;   r7  Subroutine return address
;

; ------------------------------------------------------------------------------
; Constants
; ------------------------------------------------------------------------------

; All of the register offsets are offsets from 0xfffffe00
.define DMA_ADDR_LOW 0x00
.define DMA_ADDR_HIGH 0x01
.define DMA_LENGTH 0x02
.define DMA_STATUS 0x03
.define DMA_DATA 0x04
.define PIPELINE_FLAGS 0x05
.define FENCE_COUNTER 0x06
.define SCRATCHPAD_0 0x08
.define SCRATCHPAD_1 0x09

.define FRAG_SHADER_L 0x104
.define FRAG_SHADER_H 0x105
.define NUM_VARYINGS 0x106
.define TILE_OFFSET_X 0x107
.define TILE_OFFSET_Y 0x108
.define TILE_WRITE_ADDR_L 0x109
.define TILE_WRITE_ADDR_H 0x10a
.define TILE_WRITE_STRIDE 0x10b
.define TILE_WRITE_START 0x10c
.define TILE_CLEAR_START 0x10d
.define VERTEX_VPM_ADDR 0x10e
.define FENCE 0x10f

.define PF_TRI_SETUP_RDY 1
.define PF_TILE_WR_DONE 2

.define MAX_CMD 7 ; One plus the highest command code

; ------------------------------------------------------------------------------
; Main command loop
; ------------------------------------------------------------------------------

_start:             loadi   r1, 0xfffffe00           ; Load control register base address
                    loadi   r6, 1024                 ; Load stack pointer

idle_wait:          lw      r2, SCRATCHPAD_0(r1)     ; Beginning of ring
                    lw      r3, SCRATCHPAD_1(r1)     ; End of ring
                    nop
                    beq     r2, r3, idle_wait        ; Buffer empty, wait

                    clear   r0
                    lea     r4, halted
                    sw      r0, (r4)                 ; Clear halted flag

                    sw      r2, DMA_ADDR_LOW(r1)     ; Store DMA base
                    sub     r0, r3, r2               ; Get command buf size (bytes)
                    srli    r0, r0, 3                ; Divide by 8 to convert to 64-bit transfers
                    subi    r0, r0, 1                ; Subtract 1
                    sw      r0, DMA_LENGTH(r1)       ; Store DMA length, start transfer

cmd_loop:           lea     r0, halted
                    lw      r0, (r0)                 ; Read halted flag
                    nop
                    bnz     r0, idle_wait            ; Done for now

                    jal     r7, get_next_word        ; Read command header

; Dispatch on packet type (first byte of header)
                    andi    r4, r0, 255              ; Mask off type byte
                    sltui   r0, r4, MAX_CMD          ; Check if type out of bounds
                    bz      r0, next_packet          ; Is out of bounds, skip
                    lw      r0, command_table(r4)    ; Get subroutine address from table
                    jalr    r7, r0                   ; Call subroutine

next_packet:        b       cmd_loop

command_table:      .word   no_op
                    .word   flush_tile
                    .word   load_shader_state
                    .word   halt
                    .word   set_tile_offset
                    .word   clear_tile
                    .word   draw_triangles


; ------------------------------------------------------------------------------
; Read the next 32-bit word from the DMA FIFO, blocking until available.
;
; Out:      r0  Next command word
; ------------------------------------------------------------------------------
get_next_word:      lw      r0, DMA_STATUS(r1)       ; DMA status
                    nop
                    bz      r0, get_next_word        ; wait until available
                    lw      r0, DMA_DATA(r1)
                    jalr    r7, r7

; ------------------------------------------------------------------------------
; No-op command, does nothing but pads out packets to DMA boundary.
; ------------------------------------------------------------------------------
no_op:              jalr    r7, r7

; ------------------------------------------------------------------------------
; Write the color tile buffer to memory and wait for it to complete.
; ------------------------------------------------------------------------------
flush_tile:         subi    r6, r6, 1
                    sw      r7, (r6)                 ; Push return address on stack

                    jal     r7, get_next_word
                    sw      r0, TILE_WRITE_ADDR_L(r1)
                    jal     r7, get_next_word
                    sw      r0, TILE_WRITE_ADDR_H(r1)
                    jal     r7, get_next_word
                    sw      r0, TILE_WRITE_STRIDE(r1)
                    clear   r0
                    sw      r0, TILE_WRITE_START(r1) ; Select color buffer
wait_flush:         lw      r2, PIPELINE_FLAGS(r1)   ; Pipeline flags
                    nop
                    andi    r2, r2, PF_TILE_WR_DONE  ; Bit 1 is tile writer done
                    bz      r2, wait_flush
                    lw      r7, (r6)                 ; Pop return address from stack
                    addi    r6, r6, 1
                    jalr    r7, r7

; ------------------------------------------------------------------------------
; Load fragment shader address and varying count.
; ------------------------------------------------------------------------------
load_shader_state:
                    subi    r6, r6, 1
                    sw      r7, (r6)                 ; Push return address on stack
                    jal     r7, get_next_word
                    sw      r0, FRAG_SHADER_L(r1)
                    jal     r7, get_next_word
                    sw      r0, FRAG_SHADER_H(r1)
                    jal     r7, get_next_word
                    sw      r0, NUM_VARYINGS(r1)
                    lw      r7, (r6)                 ; Pop return address from stack
                    addi    r6, r6, 1
                    jalr    r7, r7

halt:               movei   r0, 1
                    lea     r4, halted
                    sw      r0, (r4)                 ; Set halted flag
                    lw      r2, SCRATCHPAD_1(r1)     ; End of ring
                    nop
                    sw      r2, SCRATCHPAD_0(r1)     ; Beginning of ring
                    jalr    r7, r7

set_tile_offset:    subi    r6, r6, 1
                    sw      r7, (r6)                 ; Push return address on stack

                    jal     r7, get_next_word
                    srli    r2, r0, 16
                    sw      r2, TILE_OFFSET_X(r1)
                    andi    r2, r0, 0xffff
                    sw      r2, TILE_OFFSET_Y(r1)
                    lw      r7, (r6)                 ; Pop return address from stack

                    addi    r6, r6, 1
                    jalr    r7, r7

; ------------------------------------------------------------------------------
; Clear depth and color buffers before first render
; ------------------------------------------------------------------------------
clear_tile:         clear   r0
                    sw      r0, TILE_CLEAR_START(r1)
wait_clear:         lw      r2, PIPELINE_FLAGS(r1)   ; Pipeline flags
                    nop
                    andi    r2, r2, PF_TILE_WR_DONE  ; Bit 1 is tile writer done
                    bz      r2, wait_clear
                    jalr    r7, r7

draw_triangles:     subi    r6, r6, 1
                    sw      r7, (r6)                 ; Push return address on stack

                    lw      r4, FENCE_COUNTER(r1)    ; Stash the last fence count
                    jal     r7, get_next_word        ; Get triangle count
                    move    r5, r0                   ; r5 will maintain the count for the rest of this
triangle_loop:      lw      r0, PIPELINE_FLAGS(r1)   ; Pipeline flags
                    nop
                    andi    r0, r0, PF_TRI_SETUP_RDY ; Bit 1 is triangle setup ready
                    bz      r0, triangle_loop        ; Not ready so wait

                    xori    r0, r5, 1                ; Is this the last triangle?
                    bnz     r0, push_verts
                    movei   r0, 1
                    sw      r0, FENCE(r1)            ; Set the fence flag
push_verts:         jal     r7, get_next_word        ; Grab vertex 1 address
                    sw      r0, VERTEX_VPM_ADDR(r1)  ; Push to triangle setup
                    jal     r7, get_next_word        ; Repeat 3 times...
                    sw      r0, VERTEX_VPM_ADDR(r1)
                    jal     r7, get_next_word
                    sw      r0, VERTEX_VPM_ADDR(r1)
                    subi    r5, r5, 1                ; Decrement triangle count
                    bnz     r5, triangle_loop        ; Keep pushing if triangles left

wait_fence:         lw      r0, FENCE_COUNTER(r1)    ; Read current fence count
                    beq     r0, r4, wait_fence       ; wait if not received

                    lw      r7, (r6)                 ; Pop return address from stack
                    addi    r6, r6, 1
                    jalr    r7, r7

; ------------------------------------------------------------------------------
; Data
; ------------------------------------------------------------------------------

halted:             .word   0
