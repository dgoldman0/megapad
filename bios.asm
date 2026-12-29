; SPDX-FileCopyrightText: 2025-2026 Daniel Goldman
; SPDX-License-Identifier: Apache-2.0
; =====================================================================
;  Megapad-64 BIOS  v1.0 — ANS Forth Core + Tile Engine
; =====================================================================
;
;  A subroutine-threaded Forth interpreter on the Megapad-64.
;  v0.4 added colon definitions, control flow, VARIABLE, CONSTANT,
;  string words, NIC words, and compilation infrastructure.
;  v0.5 adds EXIT, >R/R>/R@, J, UNLOOP, +LOOP, AGAIN, S",
;  CREATE, IMMEDIATE, STATE, [, ], LITERAL, MIN, MAX, CELLS,
;  CELL+, +!, 2*, CMOVE, -ROT, <>, 0<>, 0>, ?DUP, BL, TRUE, FALSE,
;  WORD, LATEST, ON, 2!, 2@.
;
;  Register conventions
;  --------------------
;    R0  = scratch / CSR operand      (CSR-capable: R0-R7)
;    R1  = scratch / argument
;    R2  = this core's stack zone top (set by boot, preserved); on
;          core 0 the top of the RAM the BIOS uses
;    R3  = PC  (PSEL=3)
;    R4  = subroutine: emit_char
;    R5  = subroutine: key_char (blocking)
;    R6  = subroutine: print_hex_byte
;    R7  = scratch
;    R8  = UART TX base address
;    R9  = scratch / word pointer
;    R10 = string pointer for print_str
;    R11 = scratch / temp
;    R12 = scratch / counter
;    R13 = scratch / temp
;    R20 = task trampoline PC (Phase 8, SEP target for cooperative multitasking)
;    R14 = DSP (data stack pointer, grows downward)
;    R15 = RSP (return/call stack, grows downward)
;
;  Memory map (1 MiB default)
;  ----------------------------
;    0x00000 – ~BIOS end   BIOS code + dictionary + strings
;    dict_free  onward     Topology-sized private CRC owner table
;    kernel data end       User dictionary (HERE grows up)
;    ram/2 – 8  downward   Data stack   (R14 shrinks)
;    ram – 8    downward   Return stack (R15 shrinks)
;
;  MMIO
;  ----
;    UART   0xFFFF_FF00_0000_0000   TX=+0 RX=+1 STATUS=+2
;    UGeom  0xFFFF_FF00_0000_0010   COLS=+0..1 ROWS=+2..3 STATUS=+4 CTRL=+5
;    Timer  0xFFFF_FF00_0000_0100   COUNT=+0..+3 CTRL=+8
;    RTC    0xFFFF_FF00_0000_0B00   UPTIME=+0..7 EPOCH=+8..F SEC=+10 MIN=+11 HOUR=+12 CTRL=+18
;    NIC    0xFFFF_FF00_0000_0400   CMD=+0 STATUS=+1 DMA=+2..+9
;    Mbox   0xFFFF_FF00_0000_0500   DATA=+0..7 SEND=+8 STATUS=+9 ACK=+A
;    Spin   0xFFFF_FF00_0000_0600   ACQUIRE=+N*4 RELEASE=+N*4+1
;    CRC    ISA-only (EXT.CRYPTO FB 00-06; no MMIO)
;    SHA-2  ISA-only (EXT.CRYPTO FB 10-16; no MMIO)
;
;  Multicore CSRs
;  ----
;    0x20  COREID    read-only, hardware core ID (0-3)
;    0x21  NCORES    read-only, number of cores
;    0x22  MBOX      read = pending IPI mask; write = send IPI to target
;    0x23  IPIACK    write = ACK IPI from source core
;
;  Per-core stacks (1 MiB RAM)
;  ----
;    Core 0:  RSP=0x100000  DSP=0x80000
;    Core 1:  RSP=0xF0000   DSP=0xE8000  (64 KiB zone, split 32K/32K)
;    Core 2:  RSP=0xE0000   DSP=0xD8000
;    Core 3:  RSP=0xD0000   DSP=0xC8000
;
;  Boot derives them from COREID and System Info, since every register is
;  zero at reset.  Full core n's zone top, kept in R2, is T - n * 64 KiB,
;  where T is Bank 0's size or 1 MiB, whichever is smaller.  Core 0's
;  return stack starts at T and its data stack at T / 2; a worker's return
;  stack starts at its zone top and its data stack 32 KiB below.
; =====================================================================

; === Entry point (address 0x0000) ===
boot:
    ; Open hardware stack bounds and select R14 as data stack before moving
    ; any pointer; a trap through an empty IVT slot re-enters address 0 with
    ; the previous bounds still installed.  Microcores ignore these writes.
    ldi r0, 0
    csrw 0x27, r0                       ; DS_FLOOR = 0
    csrw 0x29, r0                       ; RS_FLOOR = 0
    ldi64 r0, 0xFFFF_FFFF_FFFF_FFFF
    csrw 0x28, r0                       ; DS_TOP = UINT64_MAX
    csrw 0x2A, r0                       ; RS_TOP = UINT64_MAX
    ldi r0, 14
    csrw 0x2C, r0                       ; DSSEL = 14
    csrr r0, 0x20                       ; R0 = COREID (CSR 0x20)

    ; ---- This full core's zone top in R2 (see the stack layout above) ----
    ; Microcores branch to microcore_entry, where they derive their 4 KiB
    ; spill/return stack zone from COREID, NUM_FULL, and BANK0_SIZE.
    ldi64 r11, 0xFFFF_FF00_0000_0348    ; SysInfo NUM_FULL
    ldn r1, r11
    cmp r0, r1
    brcs .boot_micro_core               ; C=1: COREID >= NUM_FULL
    ldi64 r11, 0xFFFF_FF00_0000_0308    ; SysInfo BANK0_SIZE
    ldn r2, r11
    ldi64 r11, 0x100000
    cmp r2, r11
    brcc .boot_zone_top                 ; C=0: Bank 0 is below 1 MiB
    mov r2, r11
.boot_zone_top:
    mov r1, r0
    ldi r7, 16
    shl r1, r7                          ; COREID * 64 KiB
    sub r2, r1

    ; ---- Multicore gate: route secondary cores away ----
.boot_gate:
    cmpi r0, 0
    breq .boot_primary_core
    ; The BIOS now exceeds LBR's signed 16-bit reach.  Transfer through R10,
    ; then restore the normal R3 program-counter selector at the far entry.
    ldi64 r10, secondary_core_entry
    sep r10                             ; cores 1-3 jump away
.boot_micro_core:
    ldi64 r10, microcore_entry
    sep r10                             ; microcores 4-15 jump away
.boot_primary_core:

    ; ---- Core 0 continues normal BIOS boot ----
    ; R15 = RSP = zone top
    mov r15, r2

    ; DSP = zone top / 2  (compute in scratch so R14 moves straight in bounds)
    mov r11, r2
    lsri r11, 1
    mov r14, r11

    ; UART base in R8
    ldi64 r8, 0xFFFF_FF00_0000_0000

    ; Subroutine pointers
    ldi64 r4, emit_char
    ldi64 r5, key_char
    ldi64 r6, print_hex_byte

    ; R19 = TX ring buffer descriptor (persistent across all calls)
    ldi64 r11, tx_ring
    mov   r19, r11

    ; Discover the emulator-only batching extension once.  Real RTL reports
    ; zero and uses the architectural TX_READY/TX_DATA path; the emulator
    ; reports bit 0 and retains the existing RAM-ring batch behavior.
    ldi64 r11, 0xFFFF_FF00_0000_0007  ; UART_CAPS
    ld.b  r12, r11
    andi  r12, 0x01                    ; TX_RING_BATCH
    ldi64 r11, var_uart_caps
    str   r11, r12

    ; RAM survives a warm reset.  Discard any interrupted output batch before
    ; conditionally registering it with the freshly reset UART.
    ldi   r1, 0
    str   r19, r1

    cmpi  r12, 0
    breq  .boot_uart_ready
    ; Register TX ring buffer with UART (write descriptor addr to UART+0x08).
    ldi64 r11, 0xFFFF_FF00_0000_0008
    str r11, r19
.boot_uart_ready:

    ; Phase 3: JIT NEXT/EXIT dispatch registers
    ; (ldi64 can't target R16+ — EXT prefix conflict; use mov)
    ldi64 r11, forth_next
    mov   r16, r11
    ldi64 r11, forth_exit
    mov   r17, r11

    ; RAM survives a warm reset.  Streaming SHA-2 contexts can contain
    ; partial message bytes and intermediate digests, so erase every
    ; per-core context before any auto-booted code can observe them.
    ldi64 r11, sha256_wipe_all_contexts
    call.l r11
    ldi64 r11, sha512_wipe_all_contexts
    call.l r11

    ; Enable timer
    ldi64 r11, 0xFFFF_FF00_0000_0108
    ldi r1, 0x01
    st.b r11, r1

    ; ---- Port I/O Bridge CSR init (MMIO 0x0880) ----
    ; Write 7 remap entries + enable bridge.
    ; Layout: +0x00 port1, +0x02 port2, … +0x0C port7, +0x0E CTRL
    ldi64 r11, 0xFFFF_FF00_0000_0880

    ldi  r1, 0x000              ; port 1 → UART TX (0x000)
    st.h r11, r1
    addi r11, 2

    ldi  r1, 0x418              ; port 2 → NIC DMA_PUSH (0x418)
    st.h r11, r1
    addi r11, 2

    ldi  r1, 0x210              ; port 3 → Disk DMA_PUSH (0x210)
    st.h r11, r1
    addi r11, 2

    ldi  r1, 0                 ; port 4 → disabled (CRC is now ISA-only)
    st.h r11, r1
    addi r11, 2

    ldi  r1, 0                  ; port 5 → disabled (SHA-2 is now ISA-only)
    st.h r11, r1
    addi r11, 2

    ldi  r1, 0xA0C              ; port 6 → FB BASE_PUSH (0xA0C)
    st.h r11, r1
    addi r11, 2

    ldi  r1, 0x000              ; port 7 → disabled (0)
    st.h r11, r1
    addi r11, 2

    ldi  r1, 0x01               ; BRIDGE_CTRL: enable=1
    st.h r11, r1

    ; Install IVT for bus-fault
    ldi64 r0, ivt_table
    csrw 0x04, r0

    ; --- Initialise Forth variables ---
    ldi r1, 0
    ldi64 r11, var_state
    str r11, r1               ; STATE = 0 (interpreting)
    ldi64 r11, var_task_active
    str r11, r1               ; core 0 starts in foreground task context

    ; RAM survives warm reset.  A callback points into loaded KDOS code and
    ; an armed interval belongs to that KDOS instance, so neither may survive
    ; into the fresh Bank-0 interpreter.  Clear the active marker first.
    ldi64 r11, var_dict_limit
    str r11, r1
    ldi64 r11, var_dict_base
    str r11, r1
    ldi64 r11, var_dict_fault_xt
    str r11, r1
    ldi64 r11, var_fault_xt
    str r11, r1
    ldi64 r11, var_quit_xt
    str r11, r1

    ; A boot's identity belongs to this boot: the file it loads first may
    ; differ from the one the last boot loaded.
    ldi64 r11, var_boot_id
    str r11, r1
    ldi64 r11, var_boot_file_seen
    str r11, r1

    ; The caller-owned dictionary index may point into external RAM which
    ; survives a warm reset.  A fresh BIOS must never inherit either that
    ; binding or an authoritative-miss claim from the previous instance.
    ldi64 r11, var_dict_index_base
    str r11, r1
    ldi64 r11, var_dict_index_slots
    str r11, r1
    ldi64 r11, var_dict_index_count
    str r11, r1
    ldi64 r11, var_dict_index_flags
    str r11, r1
    ldi64 r11, var_dict_index_epoch
    str r11, r1
    ; Like the fault callbacks, an armed index notification points into the
    ; previous KDOS instance.
    ldi64 r11, var_dict_index_notify_count
    str r11, r1
    ldi64 r11, var_dict_index_notify_xt
    str r11, r1

    ; The portable MMIO-crypto guard is a single machine-wide transaction.
    ; Hardware spinlock 8 resets independently, while these full-width owner
    ; fields and logical cursors must also be returned to their cold state on
    ; every BIOS boot before checked SHA3/Keccak/WOTS words can be observed.
    ldi64 r11, var_crypto_owner_core
    ldi64 r0, 0xFFFF_FFFF_FFFF_FFFF
    str r11, r0
    ldi r0, 0
    ldi64 r11, var_crypto_owner_task
    str r11, r0
    ldi64 r11, var_crypto_owner_kind
    str r11, r0
    ldi64 r11, var_crypto_mode
    str r11, r0
    ldi64 r11, var_crypto_phase
    str r11, r0
    ldi64 r11, var_crypto_window_offset
    str r11, r0

    ; Wipe the complete 200-byte staging area used for digest, XOF, raw state,
    ; and WOTS result publication.  It is private BIOS storage and never
    ; aliases a caller-managed span.
    ldi64 r11, crypto_scratch
    ldi r12, 25
.boot_crypto_scratch_clear:
    str r11, r0
    addi r11, 8
    dec r12
    cmpi r12, 0
    brne .boot_crypto_scratch_clear

    ldi r1, 10
    ldi64 r11, var_base
    str r11, r1               ; BASE = 10

    ; Reserve one full-width {COREID,TASK-ID} CRC owner record for every
    ; global core advertised by System Info.  This arena is rebuilt and
    ; scrubbed on every boot, before auto-booted code can observe it.
    ldi64 r11, 0xFFFF_FF00_0000_0310  ; SysInfo NUM_CORES
    ldn r12, r11
    cmpi r12, 0
    lbreq boot_bad_core_topology

    ; bytes = NUM_CORES * 16, rejecting a shift that loses high bits.
    mov r13, r12
    lsli r13, 4
    mov r0, r13
    lsri r0, 4
    cmp r0, r12
    lbrne boot_bad_core_topology

    ldi64 r1, dict_free               ; dynamic arena base
    mov r7, r1
    add r7, r13                       ; exclusive dynamic arena end
    cmp r7, r1
    lbrcc boot_bad_core_topology      ; address addition wrapped
    cmp r7, r14
    lbrcs boot_bad_core_topology      ; no room below initial data stack

    ldi64 r11, var_crc_owner_base
    str r11, r1

    ; Each record is {owner-core, owner-task}.  Publish the unowned sentinel
    ; first and keep the task field zero.  Warm resets therefore cannot retain
    ; an interrupted transaction's software ownership.
    mov r11, r1
    ldi64 r0, 0xFFFF_FFFF_FFFF_FFFF
    ldi r13, 0
.boot_crc_owner_clear:
    str r11, r0
    addi r11, 8
    str r11, r13
    addi r11, 8
    dec r12
    cmpi r12, 0
    brne .boot_crc_owner_clear

    ; Reserve the per-full-core stack-fault record table right after the CRC
    ; owner records: 8-byte header (num_full) + NUM_FULL * 32-byte entries
    ; {count, first_code, first_addr, first_pc}.
    ldi64 r11, 0xFFFF_FF00_0000_0348  ; SysInfo NUM_FULL
    ldn r12, r11
    cmpi r12, 0
    lbreq boot_bad_core_topology
    mov r13, r12
    lsli r13, 5                       ; NUM_FULL * 32
    mov r0, r13
    lsri r0, 5
    cmp r0, r12
    lbrne boot_bad_core_topology
    addi r13, 8                       ; + 8-byte num_full header
    cmpi r13, 8
    lbrcc boot_bad_core_topology
    mov r1, r7                        ; stack-fault table base
    add r7, r13                       ; new exclusive dynamic arena end
    cmp r7, r1
    lbrcc boot_bad_core_topology
    ; Require room for at least STACK_RESERVE (128 bytes) below initial R14.
    mov r0, r7
    addi r0, 64
    addi r0, 64
    cmp r0, r7
    lbrcc boot_bad_core_topology
    cmp r0, r14
    lbrcs boot_bad_core_topology

    ldi64 r11, var_stack_fault_base
    str r11, r1
    ldi64 r11, var_kernel_data_end
    str r11, r7
    str r1, r12                       ; [base + 0] = NUM_FULL
    mov r11, r1
    addi r11, 8
    mov r13, r12
    lsli r13, 2                       ; NUM_FULL * 4 cells
    ldi r0, 0
.boot_stk_fault_clear:
    str r11, r0
    addi r11, 8
    dec r13
    cmpi r13, 0
    brne .boot_stk_fault_clear

    ldi64 r11, var_kernel_data_end
    ldn r1, r11
    ldi64 r11, var_here
    str r11, r1               ; HERE = first byte after private kernel data

    ; Install core 0 foreground stack bounds (record + live CSRs):
    ;   DS_FLOOR = HERE + 128 (STACK_RESERVE), DS_TOP = R2/2
    ;   RS_FLOOR = R2/2 + 128 (1 full core) or R2 - 64 KiB + 128 (>1 full core)
    ;   RS_TOP   = R2
    mov r0, r1
    addi r0, 64
    addi r0, 64
    ldi64 r11, var_fg_ds_floor
    str r11, r0
    csrw 0x27, r0                     ; DS_FLOOR
    mov r0, r2
    lsri r0, 1
    ldi64 r11, var_fg_ds_top
    str r11, r0
    csrw 0x28, r0                     ; DS_TOP
    ; Compute layout RS_FLOOR in R0
    ldi64 r11, 0xFFFF_FF00_0000_0348  ; SysInfo NUM_FULL
    ldn r1, r11
    cmpi r1, 1
    brle .boot_rs_floor_single
    mov r0, r2
    ldi64 r11, 0x10000
    sub r0, r11                       ; R2 - 64 KiB
    br .boot_rs_floor_add_reserve
.boot_rs_floor_single:
    mov r0, r2
    lsri r0, 1                        ; R2 / 2
.boot_rs_floor_add_reserve:
    addi r0, 64
    addi r0, 64                       ; + 128 (STACK_RESERVE)
    ldi64 r11, var_fg_rs_floor_base
    str r11, r0
    ldi64 r11, var_fg_rs_floor
    str r11, r0
    csrw 0x29, r0                     ; RS_FLOOR
    mov r0, r2
    ldi64 r11, var_fg_rs_top
    str r11, r0
    csrw 0x2A, r0                     ; RS_TOP

    ldi64 r1, latest_entry
    ldi64 r11, var_latest
    str r11, r1               ; LATEST = last built-in word

    ; --- Banner ---
    ldi64 r10, str_banner
    ldi64 r11, print_str
    call.l r11

    ; Print RAM size
    mov r1, r2
    ldi64 r11, print_hex32
    call.l r11
    ldi64 r10, str_bytes_ram
    ldi64 r11, print_str
    call.l r11

    ; " ok" then fall into QUIT
    ldi64 r11, do_print_ok
    call.l r11

    ; ---- Auto-boot from disk if present ----
    ; Check disk status register bit 7 (disk present)
    ldi64 r11, 0xFFFF_FF00_0000_0201
    ld.b r1, r11
    andi r1, 0x80
    lbreq no_autoboot

    ; Read and validate the MP64FS superblock into buffer at R2/2.
    mov r9, r2
    lsri r9, 1
    subi r15, 8
    str r15, r9               ; save buf_addr on RSP
    ldi64 r11, mp64fs_validate_at
    call.l r11
    cmpi r0, 0
    lbreq autoboot_not_found

    ; Scan directory for first Forth-type file (type == 3 at offset +32)
    ldn r9, r15               ; buf_addr
    ldi r0, 0                 ; entry index
autoboot_scan:
    cmpi r0, 127
    lbrgt autoboot_not_found  ; >= 128 entries scanned

    ; entry_addr = buf + index * 48
    mov r13, r0
    lsli r13, 5               ; index * 32
    mov r10, r0
    lsli r10, 4               ; index * 16
    add r13, r10              ; index * 48
    add r13, r9

    ; Empty slots are not directory entries, regardless of stale tail bytes.
    ld.b r7, r13
    cmpi r7, 0
    breq autoboot_next

    ; Check type byte at offset +32
    mov r11, r13
    addi r11, 32
    ld.b r7, r11
    cmpi r7, 3                ; FTYPE_FORTH
    breq autoboot_found

autoboot_next:
    inc r0
    lbr autoboot_scan

autoboot_found:
    ; R13 = directory entry with type=3
    ; Build "FSLOAD <name>" in a scratch area (RSP-64 is safe)
    addi r15, 8               ; pop buf_addr
    mov r9, r15
    subi r9, 64               ; scratch area below RSP

    ; Write "FSLOAD " prefix (7 bytes)
    ldi r7, 0x46              ; 'F'
    st.b r9, r7
    mov r11, r9
    inc r11
    ldi r7, 0x53              ; 'S'
    st.b r11, r7
    inc r11
    ldi r7, 0x4C              ; 'L'
    st.b r11, r7
    inc r11
    ldi r7, 0x4F              ; 'O'
    st.b r11, r7
    inc r11
    ldi r7, 0x41              ; 'A'
    st.b r11, r7
    inc r11
    ldi r7, 0x44              ; 'D'
    st.b r11, r7
    inc r11
    ldi r7, 0x20              ; ' '
    st.b r11, r7
    inc r11

    ; Copy entry name (up to 23 chars, stop at null)
    ldi r1, 0                 ; name index
autoboot_copy_name:
    cmpi r1, 23
    breq autoboot_name_done
    mov r10, r13
    add r10, r1
    ld.b r7, r10
    cmpi r7, 0
    breq autoboot_name_done
    st.b r11, r7
    inc r11
    inc r1
    br autoboot_copy_name

autoboot_name_done:
    ; R12 = total string length = 7 (prefix) + R1 (name length)
    mov r12, r1
    addi r12, 7

    ; Push ( addr len ) and EVALUATE
    subi r14, 8
    str r14, r9                ; push string addr
    subi r14, 8
    str r14, r12               ; push string len
    ldi64 r11, w_evaluate
    call.l r11
    br no_autoboot

autoboot_not_found:
    addi r15, 8               ; pop buf_addr
no_autoboot:

    ; Fall into the outer interpreter
    ldi64 r11, forth_quit
    call.l r11
    halt

boot_bad_core_topology:
    ; A zero, overflowing, or physically impossible advertised topology
    ; cannot safely index the checked CRC owner table.
    halt

; =====================================================================
;  QUIT — the outer interpreter
; =====================================================================

; quit_keep_stack: QUIT, and the diagnostics that end a line from inside a
;   word (a compile-only word met in interpretation state, a definition word
;   out of place, a quotation mismatch, IMMEDIATE after :NONAME), end the
;   line as QUIT does and keep the data stack.  When a background slot was
;   running, the data stack pointer is the slot's: take back the
;   foreground's, which PAUSE saved on the foreground's return stack, before
;   forth_quit reuses that stack and ends the slot.  A worker goes on to
;   forth_quit as it is, which ends its job.
quit_keep_stack:
    csrr r0, 0x20
    cmpi r0, 0
    brne .qks_quit              ; a worker
    ldi64 r11, var_task_active
    ldn r0, r11
    cmpi r0, 0
    breq .qks_quit              ; core 0's foreground
    ; Install foreground data-stack bounds before moving R14 back into
    ; foreground space.  forth_quit resets return-stack bounds and R15.
    ldi64 r11, var_fg_ds_floor
    ldn r0, r11
    csrw 0x27, r0
    ldi64 r11, var_fg_ds_top
    ldn r0, r11
    csrw 0x28, r0
    ldi64 r11, var_task0_rsp
    ldn r11, r11
    ldn r14, r11                ; the foreground's DSP, as PAUSE saved it
.qks_quit:
    br forth_quit

forth_quit:
    ; The outer interpreter and the terminal are core 0's: QUIT on a worker
    ; ends its job (worker_quit, which never returns).
    csrr r0, 0x20
    cmpi r0, 0
    breq .forth_quit_core0
    ldi64 r11, worker_quit
    mov r3, r11
.forth_quit_core0:
    ; Reset foreground RS_FLOOR to layout base (in case FSLOAD exited by
    ; exception) and install foreground bounds before moving RSP.
    ldi64 r11, var_fg_rs_floor_base
    ldn r0, r11
    ldi64 r11, var_fg_rs_floor
    str r11, r0
    csrw 0x29, r0
    ldi64 r11, var_fg_ds_floor
    ldn r0, r11
    csrw 0x27, r0
    ldi64 r11, var_fg_ds_top
    ldn r0, r11
    csrw 0x28, r0
    ldi64 r11, var_fg_rs_top
    ldn r0, r11
    csrw 0x2A, r0
    ; Reset RSP to top of RAM each time
    mov r15, r2
    ; Every EVALUATE the line nested ends with it, whichever way the line
    ; ended, so the next EVALUATE starts from depth zero.
    ldi r1, 0
    ldi64 r11, var_eval_depth
    str r11, r1
    ; An uncaught ABORT/QUIT must never leave output capture or token
    ; recording active.
    ldi64 r11, var_out_cap_active
    str r11, r1
    ldi64 r11, var_tokrec_active
    str r11, r1
    ; Whatever the abandoned return stack held is gone.  ABORT, ABORT" and
    ; QUIT all pass here, so the callback installed with QUIT-XT! runs now:
    ; KDOS drops the exception frames that lived on that stack.
    ldi64 r11, var_quit_xt
    ldn r11, r11
    cmpi r11, 0
    breq forth_quit_no_callback
    call.l r11
forth_quit_no_callback:
    ; A background slot that aborts, faults or quits ends here, together
    ; with the foreground's line that ran PAUSE: its stacks and its place
    ; are gone, so the slot's entry and the running-slot mark go, and the
    ; next PAUSE finds nothing of it to resume.  The callback above ran
    ; first, while TASK-ID still named the slot, so KDOS cleared the slot's
    ; CATCH chain as well as the foreground's.
    ldi64 r11, var_task_active
    ldn r7, r11
    cmpi r7, 0
    breq .forth_quit_no_slot
    ldi64 r11, var_task_pcs
    mov r1, r7
    lsli r1, 3
    add r11, r1
    ldi r1, 0
    str r11, r1                 ; var_task_pcs[slot] = 0
    ldi64 r11, var_task_active
    str r11, r1                 ; the foreground runs again
.forth_quit_no_slot:
    ; Restore HERE if a temp IF block was active (prevent dict leak)
    ldi64 r11, var_interp_if_depth
    ldn r0, r11
    cmpi r0, 0
    breq forth_quit_no_restore
    ldi64 r11, var_interp_if_start
    ldn r0, r11
    ldi64 r11, var_here
    str r11, r0
forth_quit_no_restore:
    ; Roll back any unfinished KERNEL: definition (prevent dict leak)
    ldi64 r11, krn_abort_cleanup
    call.l r11
    ; Reset interpret-mode IF depth
    ldi r0, 0
    ldi64 r11, var_interp_if_depth
    str r11, r0

quit_loop:
    ; Prompt  "> " if interpreting (STATE=0)
    ldi64 r11, var_state
    ldn r11, r11
    cmpi r11, 0
    brne quit_no_prompt
    ldi r1, 0x3E
    sep  r4
    ldi r1, 0x20
    sep  r4
quit_no_prompt:

    ; Read a line into TIB
    ldi64 r11, read_line
    call.l r11

    ; >IN = 0
    ldi r1, 0
    ldi64 r11, var_to_in
    str r11, r1

    ; --- interpret tokens ---
interp_loop:
    ldi64 r11, parse_word
    call.l r11
    ; R9 = word addr, R12 = length (0 = EOL)
    cmpi r12, 0
    lbreq interp_line_done

    ; Any token starting with '\' is a line comment (\foo, \\, \n etc.)
    ld.b r0, r9
    cmpi r0, 0x5C             ; '\'
    lbreq interp_line_done

    ; Look up in dictionary
    ldi64 r11, find_word
    call.l r11
    ; R9 = entry (0 = not found), R1 = flags byte
    cmpi r9, 0
    breq interp_try_number
    ldi64 r11, interp_found_word
    call.l r11
    cmpi r0, 0
    lbreq interp_loop         ; compiled
    call.l r9
    lbr interp_loop

interp_try_number:
    ; Reload saved word addr/len
    ldi64 r11, var_word_addr
    ldn r9, r11
    ldi64 r11, var_word_len
    ldn r12, r11

    ldi64 r11, parse_number
    call.l r11
    ; R1 = value, R0 = 1 success / 0 fail
    cmpi r0, 0
    breq interp_undefined
    ldi64 r11, interp_found_number
    call.l r11
    lbr interp_loop

interp_undefined:
    ; Print word then " ?"
    ldi64 r11, var_word_addr
    ldn r9, r11
    ldi64 r11, var_word_len
    ldn r12, r11
    ldi64 r11, print_counted
    call.l r11
    ldi64 r10, str_undefined
    ldi64 r11, print_str
    call.l r11
    ; Restore HERE if we were in a temp IF block (prevent dict leak)
    ldi64 r11, var_interp_if_depth
    ldn r0, r11
    cmpi r0, 0
    breq interp_undef_no_restore
    ldi64 r11, var_interp_if_start
    ldn r0, r11
    ldi64 r11, var_here
    str r11, r0
interp_undef_no_restore:
    ; Roll back any unfinished KERNEL: definition
    ldi64 r11, krn_abort_cleanup
    call.l r11
    ; Reset STATE to interpret mode (recover from compile-mode errors);
    ; the unfinished definition is never published
    ldi r1, 0
    ldi64 r11, var_state
    str r11, r1
    ldi64 r11, var_compile_active
    str r11, r1
    ldi64 r11, var_def_entry
    str r11, r1
    ; Reset interpret-mode IF depth (recover from unfinished temp blocks)
    ldi64 r11, var_interp_if_depth
    str r11, r1
    ; Abort rest of line
    lbr quit_loop

interp_line_done:
    ; Hardware stack bounds check every push and pop; only print " ok"
    ; in interpret mode (STATE=0).
    ldi64 r11, var_state
    ldn r11, r11
    cmpi r11, 0
    lbrne quit_loop            ; STATE=1 → compiling, suppress ok
    ldi64 r11, do_print_ok
    call.l r11
    lbr quit_loop

; =====================================================================
;  What the interpreter does with a token
; =====================================================================
; QUIT's loop, EVALUATE and TOKEN-REPLAY each find their next token their
; own way: from the terminal's line, from a string, from a recorded stream.
; What happens to a token once it is known to be a word or a number is
; stated here once.

; interp_found_word: R9 = dictionary entry, R1 = its flags byte.
;   While interpreting, and for an IMMEDIATE word at any time, the word
;   is to run.  Otherwise it is compiled: inlined by the JIT or called.
;   Returns R0 = 0 when the word was compiled.  Returns R0 = 1 with R9 =
;   the word's code when it is to run.  The caller makes that call, so the
;   word finds the return stack one call below its front end, as it always
;   has; RP@ shows the depth.
interp_found_word:
    ldi64 r11, var_state
    ldn r11, r11
    cmpi r11, 0
    breq interp_found_run     ; STATE=0: interpret
    ldi64 r11, var_kernel_compiling
    ldn r0, r11
    cmpi r0, 0
    breq .interp_found_normal_compile
    ldi64 r11, krn_interp_word
    call.l r11
    ret.l
.interp_found_normal_compile:
    mov r0, r1
    andi r0, 0x80
    brne interp_found_run_flush
    ; Not IMMEDIATE: JIT inline or compile a call
    ldi64 r11, jit_compile_word
    call.l r11
    ldi r0, 0
    ret.l
interp_found_run_flush:
    ; An IMMEDIATE word may emit code at HERE: clear the peephole state
    ldi r0, 0
    ldi64 r11, var_jit_last_type
    str r11, r0
interp_found_run:
    ldi64 r11, entry_to_code
    call.l r11
    ; R9 = code pointer, for the caller to run
    ldi r0, 1
    ret.l

; interp_found_number: R1 = value.
;   While compiling it becomes a literal, compact where the JIT has a
;   compact form; otherwise it is pushed.
interp_found_number:
    ldi64 r11, var_state
    ldn r11, r11
    cmpi r11, 0
    breq interp_number_push
    ldi64 r11, var_kernel_compiling
    ldn r0, r11
    cmpi r0, 0
    breq .interp_num_normal
    ldi64 r11, krn_compile_literal
    call.l r11
    ret.l
.interp_num_normal:
    ldi64 r11, jit_compile_literal
    call.l r11
    ret.l
interp_number_push:
    subi r14, 8
    str r14, r1
    ret.l

; =====================================================================
;  I/O Primitives
; =====================================================================

; emit_char: write byte R1 to the selected UART path [SEP dispatch — Phase 1]
; R19 = persistent pointer to tx_ring descriptor (+0=head, +8=buf[4096])
; Preserves all registers (R11 saved/restored on R15 stack).
emit_char:
    seq                         ; Q ← 1 (UART busy semaphore)
    subi r15, 8
    str  r15, r11               ; save R11
    ldi64 r11, ring_write
    call.l r11
    ldn  r11, r15               ; restore R11
    addi r15, 8
    req                         ; Q ← 0 (UART idle)
    sep  r3                     ; return via register switch
    br   emit_char              ; re-entry trampoline

; --- TX Ring Buffer --------------------------------------------------------
; The ring buffer is an *emulator-side* optimisation: it converts N per-byte
; MMIO traps (expensive Python round-trips) into N fast RAM writes + 1 MMIO
; flush.  On real hardware an MMIO store is a single bus cycle, so the
; speedup disappears.  To be useful on FPGA/ASIC the SoC would need a small
; DMA engine wired to TX_FLUSH that reads from the ring descriptor and feeds
; the UART TX FIFO autonomously.  The buffer layout (head + contiguous data)
; is already DMA-friendly by design.
; --------------------------------------------------------------------------

; ring_write: write byte R1 through the boot-selected UART path.
;
; This is the one callable byte writer used by EMIT, TYPE, CR/LF, boot strings,
; and diagnostics.  Keeping the capability branch here is mandatory: callers
; that bypass the SEP EMIT wrapper must work on real RTL where the host batching
; extension is absent and the RAM ring was never registered.
; R19 = persistent descriptor pointer (+0=head, +8=buf[4096]).
; Clobbers: R11 only.  Preserves R0, R7, R9, R12, R13, R14, R15.
ring_write:
    ldi64 r11, var_out_cap_active
    ldn   r11, r11
    cmpi  r11, 0
    brne  rw_capture
    ldi64 r11, var_uart_caps
    ldn   r11, r11
    andi  r11, 0x01
    cmpi  r11, 0
    breq  uart_write_direct
    br    ring_write_batch

rw_capture:
    subi  r15, 8
    str   r15, r7
    subi  r15, 8
    str   r15, r12
    ldi64 r11, var_out_cap_len
    ldn   r7, r11
    ldi64 r12, var_out_cap_max
    ldn   r12, r12
    cmp   r7, r12
    brcs  rw_capture_done       ; unsigned len >= max: drop byte cleanly
    ldi64 r12, var_out_cap_buf
    ldn   r12, r12
    add   r12, r7
    st.b  r12, r1
    inc   r7
    str   r11, r7
rw_capture_done:
    ldn   r12, r15
    addi  r15, 8
    ldn   r7, r15
    addi  r15, 8
    ret.l

; Host batching path. The capability probe guarantees that the descriptor was
; registered before any caller can reach this label.
ring_write_batch:
    ldn r11, r19              ; r11 = head
    add r11, r19              ; r11 = &tx_ring + head
    addi r11, 8              ; r11 = &tx_ring_buf[head]
    st.b r11, r1             ; buf[head] = byte
    sub r11, r19              ; r11 = head + 8
    subi r11, 8              ; r11 = head
    inc r11                  ; head++
    str r19, r11             ; store new head
    ; Auto-flush if head >= 4096 (buffer full)
    lsri r11, 12             ; r11 >>= 12; non-zero means >= 4096
    cmpi r11, 0
    brne rw_overflow
    ret.l
rw_overflow:
    ; Trigger MMIO flush — Python drains buffer and resets head to 0
    ldi64 r11, 0xFFFF_FF00_0000_0006
    st.b r11, r11            ; write to UART TX_FLUSH (value ignored)
    ret.l

uart_write_direct:
    ; Hardware path: hold the caller's byte in R1 while polling FIFO space.
    ; Only R11 is temporary, matching every existing ring_write caller.
    ldi64 r11, 0xFFFF_FF00_0000_0002  ; UART_STATUS
    ld.b  r11, r11
    andi  r11, 0x01                    ; TX_READY
    cmpi  r11, 0
    breq  uart_write_direct
    ldi64 r11, 0xFFFF_FF00_0000_0000  ; UART_TX_DATA
    st.b  r11, r1
    ret.l

; tx_flush: publish an emulator ring batch or wait for physical line idle.
; Safe to call from any context (SEP routines, subroutines).
; Clobbers: R11 only.
tx_flush:
    ldi64 r11, var_uart_caps
    ldn   r11, r11
    andi  r11, 0x01
    cmpi  r11, 0
    breq  txf_direct
    ldn r11, r19              ; head
    cmpi r11, 0
    breq txf_done             ; nothing to flush
    ldi64 r11, 0xFFFF_FF00_0000_0006
    st.b r11, r11            ; trigger MMIO flush
    br txf_done
txf_direct:
    ; TX_EMPTY is architectural line idle: FIFO empty and shifter inactive.
    ldi64 r11, 0xFFFF_FF00_0000_0002  ; UART_STATUS
    ld.b  r11, r11
    andi  r11, 0x20                    ; TX_EMPTY
    cmpi  r11, 0
    breq  txf_direct
txf_done:
    ret.l

; key_char: blocking read -> R1  [SEP dispatch — Phase 1]
; Flushes TX ring buffer before blocking so pending output is visible.
key_char:
    ldi64 r11, tx_flush
    call.l r11                  ; flush pending TX before blocking
    ldi64 r13, 0xFFFF_FF00_0000_0002
kc_poll:
    ld.b r1, r13
    andi r1, 0x02
    cmpi r1, 0
    brne kc_ready
    ldi r1, 0                   ; no deadline: wait for input or an interrupt
    ldi64 r11, idle_until
    call.l r11
    br kc_poll
kc_ready:
    ldi64 r13, 0xFFFF_FF00_0000_0001
    ld.b r1, r13
    sep  r3                     ; return via register switch
    br   key_char               ; re-entry trampoline

; idle_until: sleep this core until an interrupt request or the RTC uptime
;   reaching R1 (R1 = 0 sets no deadline).  See IDL and WAKE_MS in
;   docs/isa-reference.md.  Interrupts stay masked while it sleeps, so IDL
;   wakes on the UART and NIC receive requests it enables without vectoring
;   (the IVT has no handler for them).  Then WAKE_MS, the device enables,
;   and IE are restored, and a pending timer or IPI interrupt is taken as
;   usual.  UART and NIC requests reach core 0 only.  On core 0 an IPI is
;   a wake-up: the sleep acknowledges every IPI pending when it ends, so a
;   request no handler takes cannot hold later sleeps awake.  A sender
;   publishes its work before IPI-SEND and the caller re-checks after the
;   sleep, so an IPI that arrives before IDL is not lost.  Clobbers R11.
idle_until:
    subi r15, 8
    str r15, r0
    subi r15, 8
    str r15, r7
    csrr r0, 0x09
    subi r15, 8
    str r15, r0                 ; saved IE
    ldi r7, 0
    csrw 0x09, r7
    csrw 0x26, r1               ; WAKE_MS
    csrr r0, 0x20               ; COREID
    cmpi r0, 0
    lbrne .iu_sleep
    ; UART: enable the receive request.  A byte already waiting asserts it,
    ; so IDL falls straight through.
    ldi64 r11, 0xFFFF_FF00_0000_0003   ; UART CONTROL
    ld.b r0, r11
    subi r15, 8
    str r15, r0                 ; saved UART CONTROL
    ldi r7, 1
    or r7, r0
    st.b r11, r7
    ; NIC: wake on a frame that arrives while asleep.  The receive-pending
    ; latch stays set after earlier frames, and frames nobody reads stay
    ; queued, so clear the latch and enable its request rather than waking
    ; on a queued frame.  Callers that wait for frames use a deadline.
    ldi64 r11, 0xFFFF_FF00_0000_040D   ; NIC IRQ_STATUS
    ldi r7, 1
    st.b r11, r7                ; write 1 to clear RX pending
    ldi64 r11, 0xFFFF_FF00_0000_040C   ; NIC IRQ_CTRL
    ld.b r0, r11
    subi r15, 8
    str r15, r0                 ; saved NIC IRQ_CTRL
    ldi r7, 1
    or r7, r0
    st.b r11, r7
    idl
    ; Acknowledge each pending IPI sender, from the whole mask CSR MBOX
    ; gives: a chiplet port's ID can lie above the 8 IDs MBOX_STATUS
    ; shows.  R0 and R7 are reloaded below.
    csrr r0, 0x22               ; pending sender mask
    ldi r7, 0                   ; sender ID
.iu_ack:
    cmpi r0, 0
    breq .iu_acked
    mov r11, r0
    andi r11, 1
    cmpi r11, 0
    breq .iu_ack_next
    ldi64 r11, 0xFFFF_FF00_0000_050A   ; MBOX_ACK
    st.b r11, r7
.iu_ack_next:
    lsri r0, 1
    addi r7, 1
    br .iu_ack
.iu_acked:
    ldn r0, r15
    addi r15, 8
    ldi64 r11, 0xFFFF_FF00_0000_040C
    st.b r11, r0                ; NIC IRQ_CTRL
    ldn r0, r15
    addi r15, 8
    ldi64 r11, 0xFFFF_FF00_0000_0003
    st.b r11, r0                ; UART CONTROL
    br .iu_done
.iu_sleep:
    idl
.iu_done:
    ldi r7, 0
    csrw 0x26, r7               ; clear WAKE_MS
    ldn r0, r15
    addi r15, 8
    csrw 0x09, r0               ; restore IE
    ldn r7, r15
    addi r15, 8
    ldn r0, r15
    addi r15, 8
    ret.l

; print_str: null-terminated string at R10, \n → \r\n
print_str:
    ld.b r1, r10
    cmpi r1, 0
    breq ps_done
    cmpi r1, 0x0A
    brne ps_not_lf
    ldi r1, 0x0D
    ldi64 r11, ring_write
    call.l r11
    ldi r1, 0x0A
ps_not_lf:
    ldi64 r11, ring_write
    call.l r11
    inc r10
    br print_str
ps_done:
    ret.l

; print_counted: R12 bytes starting at R9
print_counted:
    cmpi r12, 0
    breq pcnt_done
    mov r11, r9
    mov r13, r12
pcnt_loop:
    ld.b r1, r11
    sep  r4
    inc r11
    dec r13
    cmpi r13, 0
    brne pcnt_loop
pcnt_done:
    ret.l

; print_hex_byte: R1 low byte -> two hex chars  [SEP dispatch — Phase 1]
; Uses ring_write via call.l (safe inside SEP routine: R15 balanced).
; Clobbers: R11 only. Preserves R0.
print_hex_byte:
    mov r0, r1
    lsri r1, 4
    andi r1, 0x0F
    addi r1, 0x30
    cmpi r1, 0x3A
    brcc phb_h
    addi r1, 7
phb_h:
    ldi64 r11, ring_write
    call.l r11
    mov r1, r0
    andi r1, 0x0F
    addi r1, 0x30
    cmpi r1, 0x3A
    brcc phb_l
    addi r1, 7
phb_l:
    ldi64 r11, ring_write
    call.l r11
    sep  r3                     ; return via register switch
    br   print_hex_byte         ; re-entry trampoline

; print_hex32: R1 low 32 bits -> 8 hex chars
print_hex32:
    mov r7, r1
    lsri r1, 8
    lsri r1, 8
    lsri r1, 8
    andi r1, 0xFF
    sep  r6
    mov r1, r7
    lsri r1, 8
    lsri r1, 8
    andi r1, 0xFF
    sep  r6
    mov r1, r7
    lsri r1, 8
    andi r1, 0xFF
    sep  r6
    mov r1, r7
    andi r1, 0xFF
    sep  r6
    ret.l

; print_crlf
print_crlf:
    ldi r1, 0x0D
    ldi64 r11, ring_write
    call.l r11
    ldi r1, 0x0A
    ldi64 r11, ring_write
    call.l r11
    ret.l

; do_print_ok:  print " ok\n"
do_print_ok:
    ldi64 r10, str_ok
    ldi64 r11, print_str
    call.l r11
    ret.l

; print_space
print_space:
    ldi r1, 0x20
    sep  r4
    ret.l

; =====================================================================
;  MMIO Byte-Serialization Helpers  [Phase 7]
; =====================================================================
;
; Shared routines for writing multi-byte values to ascending MMIO
; offsets in little-endian byte order.  Replaces the copy-pasted
; mov/lsri/st.b/inc chains in NIC, disk, and framebuffer words.
;
; The 1802 MEMALU family (0x8) has no "store D to memory" instruction,
; so we cannot use pure D-accumulator byte output here.  Instead we
; use a rolling-shift through R7: copy once, then lsri+st.b per byte.
; GLO/GHI don't help for writes (ghi+plo+st.b = 6 bytes vs lsri+st.b
; = 4 bytes).  The win is deduplication + eliminating cascading shifts.

; write_mmio_addr8_le: write R1[63:0] as 8 little-endian bytes
;   Entry: R0 = MMIO destination, R1 = source value
;   Exit:  R0 points at last byte written (advanced by 7 from entry)
;   Preserves: R1
;   Clobbers: R7
write_mmio_addr8_le:
    sex  r0                   ; R(X) = MMIO destination
    glo  r1                   ; D ← R1[7:0]
    stxi                      ; byte 0
    ghi  r1                   ; D ← R1[15:8]
    stxi                      ; byte 1
    mov  r7, r1
    lsri r7, 8
    lsri r7, 8
    glo  r7                   ; D ← R1[23:16]
    stxi                      ; byte 2
    ghi  r7                   ; D ← R1[31:24]
    stxi                      ; byte 3
    mov  r7, r1
    lsri r7, 8
    lsri r7, 8
    lsri r7, 8
    lsri r7, 8
    glo  r7                   ; D ← R1[39:32]
    stxi                      ; byte 4
    ghi  r7                   ; D ← R1[47:40]
    stxi                      ; byte 5
    lsri r7, 8
    lsri r7, 8
    glo  r7                   ; D ← R1[55:48]
    stxi                      ; byte 6
    ghi  r7                   ; D ← R1[63:56]
    stxi                      ; byte 7
    sex  r2                   ; restore XSEL
    ret.l

; write_mmio_u32_le: write R1[31:0] as 4 LE bytes
;   Entry: R0 = MMIO destination, R1 = source value
;   Exit:  R0 points at last byte written (advanced by 3 from entry)
;   Preserves: R1
;   Clobbers: R7
write_mmio_u32_le:
    sex  r0                   ; R(X) = MMIO destination
    glo  r1                   ; D ← R1[7:0]
    stxi                      ; byte 0
    ghi  r1                   ; D ← R1[15:8]
    stxi                      ; byte 1
    mov  r7, r1
    lsri r7, 8
    lsri r7, 8
    glo  r7                   ; D ← R1[23:16]
    stxi                      ; byte 2
    ghi  r7                   ; D ← R1[31:24]
    stxi                      ; byte 3
    sex  r2                   ; restore XSEL
    ret.l

; read_mmio_u32_le: read four ascending byte-wide MMIO registers as LE u32.
;   Entry: R11 = MMIO source address
;   Exit:  R7 = zero-extended value, R11 advanced by 3
;   Preserves: R1, R9, R12, R13
;   Clobbers: R10
; Disk MMIO is byte-wide in RTL even when the CPU issued LD.W, so qualified
; controller code must use this serializer for TOTAL, COMPLETE, and MEDIA_GEN.
read_mmio_u32_le:
    ld.b r7, r11
    inc r11
    ld.b r10, r11
    lsli r10, 8
    or r7, r10
    inc r11
    ld.b r10, r11
    lsli r10, 8
    lsli r10, 8
    or r7, r10
    inc r11
    ld.b r10, r11
    lsli r10, 8
    lsli r10, 8
    lsli r10, 8
    or r7, r10
    ret.l

; =====================================================================
;  Line Input
; =====================================================================

; line_rubout: the BS/DEL edit that read_line and ACCEPT share.  R12
;   counts the bytes stored so far.  When it is nonzero, the last byte is
;   dropped and BS, space, BS erase it from the terminal; with nothing
;   stored it does nothing.  Only R1 and R12 change, since emit_char
;   changes no register.
line_rubout:
    cmpi r12, 0
    breq line_rubout_done
    dec r12
    ldi r1, 0x08
    sep  r4
    ldi r1, 0x20
    sep  r4
    ldi r1, 0x08
    sep  r4
line_rubout_done:
    ret.l

; read_line: read into tib_buffer, handle BS, echo.
;   Sets var_tib_len.
read_line:
    ldi64 r9, tib_buffer
    ldi r12, 0
rl_loop:
    sep  r5                 ; key_char -> R1
    ; CR / LF → done
    cmpi r1, 0x0D
    breq rl_done
    cmpi r1, 0x0A
    breq rl_done
    ; Backspace
    cmpi r1, 0x08
    breq rl_bs
    cmpi r1, 0x7F
    breq rl_bs
    ; Printable? >= 0x20
    cmpi r1, 0x20
    brcc rl_loop              ; carry clear = R1 < 0x20 → skip control chars
    ; Store if room (max 255)
    cmpi r12, 0xFF
    breq rl_loop
    mov r13, r9
    add r13, r12
    st.b r13, r1
    inc r12
    sep  r4                 ; echo
    br rl_loop
rl_bs:
    ldi64 r11, line_rubout
    call.l r11
    br rl_loop
rl_done:
    ldi64 r11, print_crlf
    call.l r11
    ldi64 r11, var_tib_len
    str r11, r12
    ret.l

; =====================================================================
;  Word Parsing
; =====================================================================

; parse_word: skip spaces, delimit next word.
;   Uses var_to_in (offset into TIB).
;   Returns R9=word addr, R12=length (0 if EOL).
;   Saves to var_word_addr / var_word_len.
parse_word:
    ldi64 r11, var_to_in
    ldn r13, r11              ; >IN
    ldi64 r9, tib_buffer
    ldi64 r11, var_tib_len
    ldn r7, r11               ; TIB length

    ; skip leading spaces
pw_skip:
    cmp r13, r7
    breq pw_empty             ; == end
    brgt pw_empty             ; > end
    mov r11, r9
    add r11, r13
    ld.b r0, r11
    cmpi r0, 0x20
    brne pw_start
    inc r13
    br pw_skip
pw_empty:
    ldi r12, 0
    ldi64 r11, var_to_in
    str r11, r13
    ret.l

pw_start:
    mov r12, r13              ; remember start offset

    ; scan to space or end
pw_scan:
    cmp r13, r7
    breq pw_end
    brgt pw_end
    mov r11, r9
    add r11, r13
    ld.b r0, r11
    cmpi r0, 0x20
    breq pw_end
    inc r13
    br pw_scan

pw_end:
    ; Update >IN
    ldi64 r11, var_to_in
    str r11, r13
    ; R9 = TIB + start
    ldi64 r9, tib_buffer
    add r9, r12
    ; Length = current - start
    mov r0, r13
    sub r0, r12
    mov r12, r0
    ; Save for error messages
    ldi64 r11, var_word_addr
    str r11, r9
    ldi64 r11, var_word_len
    str r11, r12
    ret.l

; =====================================================================
;  Dictionary Lookup  (EXT.DICT cache plus caller-backed side index)
; =====================================================================

; find_word: search dictionary for word at R9 (len R12).
;   Returns R9=entry (0=not found), R1=flags byte.
;
;   Fast path:  Build an uppercase counted string in a per-call pad, then
;   DFIND into the hardware 4-way set-associative cache.  If hit,
;   return immediately.  On miss, consult any stable bound side index for an
;   exact positive; only an empty slot in an authoritative generation proves
;   absence.  Unbound, non-authoritative-negative, and full-probe results fall
;   back to the linked list.  Every stable non-cache positive is demand-filled.

find_word:
    ; Save the caller's R10, an even seqlock snapshot, and a private 32-byte
    ; counted-key pad for the whole lookup.  Index probing clobbers R10, so the
    ; epoch lives in this return-stack frame; after a miss R10 temporarily keeps
    ; the original query for late-DINS repair.  Per-call keys prevent readers on
    ; different cores from corrupting each other's cache operation.
    subi r15, 48
    str r15, r10
    ldi64 r11, var_dict_index_epoch
    ldn r0, r11
    mov r11, r15
    addi r11, 8
    str r11, r0
    andi r0, 0x01
    cmpi r0, 0
    lbrne fw_linked_no_cache

    ; EXT.DICT stores at most 31 name bytes and the private pad is one count
    ; byte plus those 31 bytes.  Longer dictionary names remain valid, but must
    ; take the linked-list path without touching the accelerator scratch.
    cmpi r12, 32
    brcs fw_slow
    ; ---- build uppercase counted string in the private pad ----
    mov r11, r15
    addi r11, 16              ; private counted-key pad
    st.b r11, r12             ; pad[0] = name length
    ldi r0, 0                 ; copy index
fw_build:
    cmp r0, r12
    breq fw_dfind
    mov r1, r9
    add r1, r0
    ld.b r7, r1               ; source char
    ; to upper
    cmpi r7, 0x61
    brcc fw_bu_skip
    cmpi r7, 0x7B
    brcs fw_bu_skip
    subi r7, 0x20
fw_bu_skip:
    mov r1, r11
    inc r1
    add r1, r0
    st.b r1, r7               ; pad[1+i] = uppercased char
    inc r0
    br fw_build

fw_dfind:
    ; DFIND: R0 ← cached entry addr if hit, Z=1
    mov r13, r15
    addi r13, 16              ; private counted-key pad
    dfind r0, r13
    brne fw_slow               ; Z=0 → cache miss, authoritative lookup
    ; Read every protected result field before the final epoch sample.  A hit
    ; is usable only if no writer crossed while DFIND or the header read ran.
    mov r7, r0
    mov r11, r7
    addi r11, 8
    ld.b r1, r11              ; protected flags/length byte
    ldi64 r11, var_dict_index_epoch
    ldn r0, r11
    mov r11, r15
    addi r11, 8
    ldn r11, r11
    cmp r0, r11
    lbrne fw_linked_no_cache
    ; ---- cache hit ----
    mov r9, r7                 ; R9 = entry address
    lbr fw_return

fw_slow:
    ; DFIND miss and long-name entry both reach here.  If a writer crossed the
    ; snapshot, bypass both accelerators and avoid demand fill.
    ldi64 r11, var_dict_index_epoch
    ldn r0, r11
    mov r11, r15
    addi r11, 8
    ldn r11, r11
    cmp r0, r11
    lbrne fw_linked_no_cache

    ; A stable bound index is always usable for exact positive hits.  Only an
    ; authoritative table may turn an empty slot into a definitive negative;
    ; saturated/non-authoritative tables still avoid linked walks for names
    ; whose latest binding is present.
    ldi64 r11, var_dict_index_flags
    ldn r0, r11
    andi r0, 0x01              ; DICT_INDEX_BOUND
    cmpi r0, 0
    breq fw_linked
    ldi64 r11, dict_index_probe
    call.l r11                 ; R0=empty/exact/exhausted, R13=slot/candidate
    ; Capture all protected state before the final epoch sample.  The epoch
    ; closes the BUILDING->AUTHORITATIVE ABA case and any binding replacement
    ; which crossed the potentially long probe.
    mov r7, r0                 ; preserve probe result
    ldi64 r11, var_dict_index_flags
    ldn r10, r11              ; protected flags for result routing
    ldi64 r11, var_dict_index_epoch
    ldn r0, r11
    mov r11, r15
    addi r11, 8
    ldn r11, r11
    cmp r0, r11
    lbrne fw_linked_no_cache
    mov r0, r10
    mov r11, r10
    andi r11, 0x04
    cmpi r11, 0
    lbrne fw_linked_no_cache
    mov r11, r0
    andi r11, 0x01             ; binding must remain installed
    cmpi r11, 0
    lbreq fw_linked
    mov r0, r7
    cmpi r0, 1
    breq fw_index_hit          ; exact hit, already name-verified
    cmpi r0, 0
    lbrne fw_linked            ; a bounded full probe cannot prove absence
    mov r0, r10
    andi r0, 0x02              ; only AUTH makes an empty slot definitive
    cmpi r0, 0
    lbreq fw_linked
    lbr fw_miss

fw_index_hit:
    mov r13, r1                ; probe returns the entry separately from slot
    lbr fw_hit

fw_linked:
    ldi r0, 0                 ; normal fallback demand-fills a positive result
    lbr fw_linked_enter
fw_linked_no_cache:
    ldi r0, 1                 ; publication barrier: do not touch EXT.DICT
fw_linked_enter:
    subi r15, 8
    str r15, r0
    ; ---- correctness fallback: linked-list traversal ----
    ldi64 r11, var_latest
    ldn r13, r11              ; current entry

fw_loop:
    cmpi r13, 0
    lbreq fw_linked_miss

    ; flags+len at entry+8
    mov r11, r13
    addi r11, 8
    ld.b r7, r11              ; flags|len
    mov r0, r7
    andi r0, 0x7F             ; name length

    cmp r0, r12
    lbrne fw_next

    ; Compare names (case-insensitive)
    mov r11, r13
    addi r11, 9               ; entry name start
    ldi r1, 0                 ; index
fw_cmp:
    cmp r1, r12
    breq fw_linked_hit

    ; Entry char → R0
    mov r0, r11
    add r0, r1
    ld.b r0, r0
    ; to upper
    cmpi r0, 0x61
    brcc fw_eu_skip
    cmpi r0, 0x7B
    brcs fw_eu_skip
    subi r0, 0x20
fw_eu_skip:

    ; Search char → R7
    mov r7, r9
    add r7, r1
    ld.b r7, r7
    ; to upper
    cmpi r7, 0x61
    brcc fw_su_skip
    cmpi r7, 0x7B
    brcs fw_su_skip
    subi r7, 0x20
fw_su_skip:

    cmp r0, r7
    lbrne fw_next
    inc r1
    br fw_cmp

fw_linked_hit:
    ldn r0, r15
    addi r15, 8
    cmpi r0, 0
    lbrne fw_linked_hit_no_cache
    ; A normal fallback may demand-fill only if it stayed in the same epoch.
    ; Otherwise a late DINS could overwrite the publisher's newer DUPD value.
    ldi64 r11, var_dict_index_epoch
    ldn r0, r11
    mov r11, r15
    addi r11, 8
    ldn r11, r11
    cmp r0, r11
    lbreq fw_hit
fw_linked_hit_no_cache:
    ; An odd or changed epoch forced this traversal.  Return the linked result
    ; but do not fill a binding which may precede the publisher's coherent DUPD.
    mov r9, r13
    mov r11, r13
    addi r11, 8
    ld.b r1, r11
    lbr fw_return

fw_hit:
    mov r11, r13
    addi r11, 8
    ld.b r1, r11              ; flags byte
    ; A long name was found through the slow path.  Do not overflow
    ; the private pad while attempting to insert it into the 31-byte cache.
    cmpi r12, 32
    brcs fw_hit_set_return
    ; ---- populate dict cache (miss-then-find) ----
    ; The per-call pad still holds the uppercase counted string from above.
    mov r10, r9               ; preserve query in saved scratch for late repair
    mov r9, r13
    mov r0, r9                ; R0 = entry addr (stored as XT)
    mov r13, r15
    addi r13, 16              ; private counted-key pad
    dins r0, r13              ; cache: uppercase_name → entry_addr
    ; A writer may cross the epoch after the pre-DINS check.  If so, remove our
    ; possibly late stale fill and resolve through the current linked head
    ; without allocating again.  DDEL is local and ordered with coherent DUPD.
    ldi64 r11, var_dict_index_epoch
    ldn r0, r11
    mov r11, r15
    addi r11, 8
    ldn r11, r11
    cmp r0, r11
    lbreq fw_hit_return
    ddel r0, r13
    mov r9, r10               ; restore original query address
    lbr fw_linked_no_cache
fw_hit_set_return:
    ; Long names do not execute DINS, so revalidate after the header-flags read
    ; here.  Short-name paths perform the equivalent final check after DINS.
    ldi64 r11, var_dict_index_epoch
    ldn r0, r11
    mov r11, r15
    addi r11, 8
    ldn r11, r11
    cmp r0, r11
    lbrne fw_linked_no_cache
    mov r9, r13
fw_hit_return:
    lbr fw_return

fw_next:
    ldn r13, r13              ; follow link
    lbr fw_loop

fw_linked_miss:
    addi r15, 8               ; discard linked-mode cell

fw_miss:
    ldi r9, 0
fw_return:
    ldn r10, r15
    addi r15, 48
    ret.l

; =====================================================================
;  Dictionary side-index internals
; =====================================================================
;
; Public flags returned by DICT-INDEX@:
;   bit 0  BOUND          caller storage is installed
;   bit 1  AUTHORITATIVE  exact misses may terminate lookup
;   bit 2  BUILDING       table rebuild or named-definition publication active
;   bit 3  SATURATED      a distinct binding could not be inserted
;
; Slot layout (16 bytes):
;   +0  u64 entry pointer -- zero is empty and this is published last
;   +8  u32 uppercase FNV-1a hash
;   +12 u8  name length (1..127)
;   +13..15 reserved zero

; Exact uppercase FNV-1a32 over R9/R12.  Truncation after each multiply is
; explicit so this agrees byte-for-byte with EXT.DICT.  Returns R7=hash and
; preserves R9/R12/R13; clobbers R0/R1/R10/R11.
dict_hash_name:
    ldi64 r7, 0x0000_0000_811C_9DC5
    ldi64 r10, 0x0000_0000_0100_0193
    ldi64 r11, 0x0000_0000_FFFF_FFFF
    ldi r0, 0
.dict_hash_loop:
    cmp r0, r12
    lbreq .dict_hash_done
    mov r1, r9
    add r1, r0
    ld.b r1, r1
    cmpi r1, 0x61
    lbrcc .dict_hash_folded
    cmpi r1, 0x7B
    lbrcs .dict_hash_folded
    subi r1, 0x20
.dict_hash_folded:
    xor r7, r1
    umul r7, r10
    and r7, r11
    inc r0
    lbr .dict_hash_loop
.dict_hash_done:
    ret.l

; Compare query R9/R12 with the header at R1, folding ASCII lowercase to
; uppercase on both sides.  Returns R0=1 for exact equality, else zero.
; Preserves R1/R9/R12/R13; clobbers R7/R10/R11.
dict_name_equal:
    mov r11, r1
    addi r11, 8
    ld.b r7, r11
    andi r7, 0x7F
    cmp r7, r12
    lbrne .dict_name_not_equal
    inc r11                    ; candidate name address
    ldi r10, 0
.dict_name_compare:
    cmp r10, r12
    lbreq .dict_name_equal

    mov r0, r11
    add r0, r10
    ld.b r0, r0
    cmpi r0, 0x61
    lbrcc .dict_name_entry_folded
    cmpi r0, 0x7B
    lbrcs .dict_name_entry_folded
    subi r0, 0x20
.dict_name_entry_folded:

    mov r7, r9
    add r7, r10
    ld.b r7, r7
    cmpi r7, 0x61
    lbrcc .dict_name_query_folded
    cmpi r7, 0x7B
    lbrcs .dict_name_query_folded
    subi r7, 0x20
.dict_name_query_folded:
    cmp r0, r7
    lbrne .dict_name_not_equal
    inc r10
    lbr .dict_name_compare

.dict_name_equal:
    ldi r0, 1
    ret.l
.dict_name_not_equal:
    ldi r0, 0
    ret.l

; Probe the installed linear table for query R9/R12.  Every path examines at
; most var_dict_index_slots slots.  Returns:
;   R0=0 empty slot, R1=0, R13=slot
;   R0=1 exact hit,  R1=entry, R13=slot
;   R0=2 full probe (caller must use linked fallback)
; R7 retains the query hash for insertion.  R9/R12 are preserved.
dict_index_probe:
    ldi64 r11, dict_hash_name
    call.l r11

    ldi64 r11, var_dict_index_slots
    ldn r10, r11              ; bounded remaining-probe count
    mov r0, r10
    subi r0, 1                ; mask (slot count is a power of two)
    and r0, r7
    lsli r0, 4
    ldi64 r11, var_dict_index_base
    ldn r13, r11
    add r13, r0

.dict_probe_slot:
    ldn r1, r13               ; entry pointer is the publication field
    cmpi r1, 0
    lbreq .dict_probe_empty

    mov r11, r13
    addi r11, 8
    ldn r11, r11              ; packed hash/length/reserved metadata
    ldi64 r0, 0x0000_0000_FFFF_FFFF
    and r0, r11               ; low u32 hash
    cmp r0, r7
    lbrne .dict_probe_next
    lsri r11, 8
    lsri r11, 8
    lsri r11, 8
    lsri r11, 8
    andi r11, 0x7F
    cmp r11, r12
    lbrne .dict_probe_next

    ; Exact comparison is mandatory even after the hash and length filter.
    ; Preserve the probe hash/count across the comparison helper.
    subi r15, 16
    str r15, r7
    mov r0, r15
    addi r0, 8
    str r0, r10
    ldi64 r11, dict_name_equal
    call.l r11
    mov r11, r15
    addi r11, 8
    ldn r10, r11
    ldn r7, r15
    addi r15, 16
    cmpi r0, 0
    lbrne .dict_probe_exact

.dict_probe_next:
    dec r10
    cmpi r10, 0
    lbreq .dict_probe_exhausted
    addi r13, 16

    ; Wrap at base + slots*16.  Installation proved this end non-wrapping.
    ldi64 r11, var_dict_index_slots
    ldn r0, r11
    lsli r0, 4
    ldi64 r11, var_dict_index_base
    ldn r11, r11
    add r0, r11
    cmp r13, r0
    lbrne .dict_probe_slot
    mov r13, r11
    lbr .dict_probe_slot

.dict_probe_empty:
    ldi r0, 0
    ret.l
.dict_probe_exact:
    ldi r0, 1
    ret.l
.dict_probe_exhausted:
    ldi r0, 2
    ret.l

; Insert one dictionary entry into the installed table.
;   R1=entry, R0=0 insert-if-absent / nonzero upsert-latest
; Returns R0=0 success (including an existing insert-if-absent binding), or
; R0=1 when no empty slot exists for a distinct name.  Rebuild uses mode zero
; while walking newest-to-oldest; ordinary publication uses upsert mode.
dict_index_insert:
    subi r15, 16
    str r15, r1               ; +0 new entry
    mov r11, r15
    addi r11, 8
    str r11, r0               ; +8 insertion mode

    mov r11, r1
    addi r11, 8
    ld.b r12, r11
    andi r12, 0x7F
    cmpi r12, 0
    lbreq .dict_insert_full    ; named entries must have a nonzero length
    mov r9, r1
    addi r9, 9
    ldi64 r11, dict_index_probe
    call.l r11
    cmpi r0, 1
    lbreq .dict_insert_exact
    cmpi r0, 0
    lbrne .dict_insert_full

    ; Empty slot: publish metadata first, entry pointer last.
    mov r11, r12
    ldi r10, 32
    shl r11, r10
    or r11, r7
    mov r10, r13
    addi r10, 8
    str r10, r11
    ldn r1, r15
    str r13, r1

    ldi64 r11, var_dict_index_count
    ldn r1, r11
    inc r1
    str r11, r1
    lbr .dict_insert_ok

.dict_insert_exact:
    mov r11, r15
    addi r11, 8
    ldn r10, r11
    cmpi r10, 0
    lbreq .dict_insert_ok      ; newest-to-oldest rebuild keeps first binding
    ldn r1, r15
    str r13, r1               ; ordinary publication updates latest binding

.dict_insert_ok:
    ldi r0, 0
    addi r15, 16
    ret.l
.dict_insert_full:
    ldi r0, 1
    addi r15, 16
    ret.l

; Clear and rebuild an already published binding.  The caller first exposes
; BOUND|BUILDING, which prevents lookup from observing partial contents.
; Returns R0=0 for complete/authoritative or 2 for saturated/non-authoritative.
dict_index_rebuild:
    ldi64 r11, var_dict_index_count
    ldi r1, 0
    str r11, r1
    ldi64 r11, var_dict_index_base
    ldn r9, r11
    ldi64 r11, var_dict_index_slots
    ldn r12, r11

.dict_rebuild_clear:
    cmpi r12, 0
    lbreq .dict_rebuild_walk_start
    str r9, r1                ; unpublish entry first
    mov r11, r9
    addi r11, 8
    str r11, r1               ; clear hash, length, and reserved bytes
    addi r9, 16
    dec r12
    lbr .dict_rebuild_clear

.dict_rebuild_walk_start:
    ldi64 r11, var_latest
    ldn r13, r11
    mov r10, r13              ; Floyd hare: rebuild must be cycle-safe
.dict_rebuild_walk:
    cmpi r13, 0
    lbreq .dict_rebuild_complete
    subi r15, 16
    str r15, r13
    mov r11, r15
    addi r11, 8
    str r11, r10
    mov r1, r13
    ldi r0, 0                 ; insert-if-absent: newest shadow wins
    ldi64 r11, dict_index_insert
    call.l r11
    mov r11, r15
    addi r11, 8
    ldn r10, r11
    ldn r13, r15
    addi r15, 16
    cmpi r0, 0
    lbrne .dict_rebuild_saturated

    ; Advance the insertion cursor once and the cycle detector twice.  Links
    ; may cross Bank 0/XMEM in either address direction, so ordering is not a
    ; validity condition.  A cycle makes the rebuild incomplete/non-authoritative.
    ldn r13, r13
    cmpi r10, 0
    lbreq .dict_rebuild_walk
    ldn r10, r10
    cmpi r10, 0
    lbreq .dict_rebuild_walk
    ldn r10, r10
    cmpi r13, 0
    lbreq .dict_rebuild_walk
    cmp r13, r10
    lbreq .dict_rebuild_saturated
    lbr .dict_rebuild_walk

.dict_rebuild_complete:
    ldi r1, 0x03              ; BOUND | AUTHORITATIVE
    ldi64 r11, var_dict_index_flags
    str r11, r1               ; final publication of authoritative state
    ldi r0, 0
    ret.l

.dict_rebuild_saturated:
    ldi r1, 0x09              ; BOUND | SATURATED
    ldi64 r11, var_dict_index_flags
    str r11, r1               ; BUILDING and AUTHORITATIVE both clear
    ldi r0, 2
    ret.l

; Private seqlock writer entry/exit.  The epoch is even while stable and odd
; throughout every LATEST/index/cache mutation.  All callers are top-level
; operations under the single-writer dictionary lock; rebuild never nests a
; second begin/end pair.  Both helpers preserve R0/R11 and every other register.
dict_epoch_begin:
    subi r15, 16
    str r15, r0
    mov r0, r15
    addi r0, 8
    str r0, r11
    ldi64 r11, var_dict_index_epoch
    ldn r0, r11
    inc r0                     ; even -> odd, before any protected mutation
    str r11, r0
    mov r0, r15
    addi r0, 8
    ldn r11, r0
    ldn r0, r15
    addi r15, 16
    ret.l

dict_epoch_end:
    subi r15, 16
    str r15, r0
    mov r0, r15
    addi r0, 8
    str r0, r11
    ldi64 r11, var_dict_index_epoch
    ldn r0, r11
    inc r0                     ; odd -> even, final publication commit
    str r11, r0
    mov r0, r15
    addi r0, 8
    ldn r11, r0
    ldn r0, r15
    addi r15, 16
    ret.l

; Enter the named-definition publication barrier before changing LATEST.
; Clear AUTH and set BUILDING while retaining BOUND/SATURATED.  The
; post-LATEST publisher below clears BUILDING only after side-index upsert and
; coherent DUPD complete.  Preserve every builder's live scratch registers.
dict_publication_begin:
    ldi64 r11, dict_epoch_begin
    call.l r11
    subi r15, 16
    str r15, r0
    mov r0, r15
    addi r0, 8
    str r0, r11
    ldi64 r11, var_dict_index_flags
    ldn r0, r11
    andi r0, 0xFD             ; clear AUTHORITATIVE
    ori r0, 0x04              ; set BUILDING/publication barrier
    str r11, r0
    mov r0, r15
    addi r0, 8
    ldn r11, r0
    ldn r0, r15
    addi r15, 16
    ret.l

; =====================================================================
;  dict_cache_seed -- publish a newly linked named definition
; =====================================================================
; Input R1=new entry.  The historical label is retained for the five native
; definition builders, but publication is now demand-only for hardware:
; side-index upsert followed by DUPD (update an existing line, never allocate).
; All caller work registers are restored, including CREATE/VARIABLE relocation
; temporaries in R13/R9.
dict_cache_seed:
    subi r15, 64
    str r15, r0
    mov r0, r15
    addi r0, 8
    str r0, r1
    addi r0, 8
    str r0, r7
    addi r0, 8
    str r0, r9
    addi r0, 8
    str r0, r10
    addi r0, 8
    str r0, r11
    addi r0, 8
    str r0, r12
    addi r0, 8
    str r0, r13

    ; Compute the stable flags to publish only after both accelerators are
    ; updated.  An unbound index returns to flags=0; a saturated table stays
    ; BOUND|SATURATED even when an existing shadow was successfully updated.
    ldi r10, 0
    ldi64 r11, var_dict_index_flags
    ldn r0, r11
    mov r7, r0
    andi r7, 0x01             ; BOUND
    cmpi r7, 0
    lbreq .dict_publish_cache
    mov r11, r15
    addi r11, 8
    ldn r1, r11
    ldi r0, 1                 ; ordinary publication upserts latest binding
    ldi64 r11, dict_index_insert
    call.l r11
    cmpi r0, 0
    lbrne .dict_publish_saturated

    ldi64 r11, var_dict_index_flags
    ldn r0, r11
    andi r0, 0x08
    cmpi r0, 0
    lbrne .dict_publish_saturated
    ldi r10, 0x03             ; BOUND | AUTHORITATIVE after complete upsert
    lbr .dict_publish_cache

    ; A distinct insertion failure invalidates negative answers before any
    ; subsequent lookup can consume an empty slot as proof of absence.
.dict_publish_saturated:
    ldi r10, 0x09             ; BOUND | SATURATED

.dict_publish_cache:
    mov r11, r15
    addi r11, 8
    ldn r1, r11               ; restore new entry for cache publication
    mov r11, r1
    addi r11, 8
    ld.b r7, r11
    andi r7, 0x7F
    cmpi r7, 32
    lbrcs .dict_publish_done  ; EXT.DICT accepts at most 31 name bytes

    ldi64 r11, dict_pad
    st.b r11, r7
    ldi r0, 0
.dict_publish_upper:
    cmp r0, r7
    lbreq .dict_publish_dupd
    mov r9, r1
    addi r9, 9
    add r9, r0
    ld.b r12, r9
    cmpi r12, 0x61
    lbrcc .dict_publish_folded
    cmpi r12, 0x7B
    lbrcs .dict_publish_folded
    subi r12, 0x20
.dict_publish_folded:
    mov r9, r11
    inc r9
    add r9, r0
    st.b r9, r12
    inc r0
    lbr .dict_publish_upper

.dict_publish_dupd:
    mov r0, r1
    ldi64 r13, dict_pad
    dupd r0, r13              ; update resident binding only; never allocate

.dict_publish_done:
    ; Keep BUILDING visible through DUPD, then publish stable flags before the
    ; epoch commit.  This helper is paired with exactly one publication begin.
    ldi64 r11, var_dict_index_flags
    str r11, r10
    ldi64 r11, dict_epoch_end
    call.l r11                ; epoch becomes even only after stable flags
    mov r0, r15
    addi r0, 8
    ldn r1, r0
    addi r0, 8
    ldn r7, r0
    addi r0, 8
    ldn r9, r0
    addi r0, 8
    ldn r10, r0
    addi r0, 8
    ldn r11, r0
    addi r0, 8
    ldn r12, r0
    addi r0, 8
    ldn r13, r0
    ldn r0, r15
    addi r15, 64
    ret.l

; Final step of the five named-definition builders and LATEST!.  When
; DICT-INDEX-NOTIFY! armed a count and the index count has reached it, disarm
; and then call the armed xt ( -- ).  The definition is completely published,
; so the callback may bind another table with DICT-INDEX! or re-arm.  Only
; scratch registers are used; the fixed-role registers stay as the builder
; left them for an ordinary Forth call.
dict_index_notify:
    ldi64 r11, var_dict_index_notify_xt
    ldn r1, r11
    cmpi r1, 0
    lbreq .dict_notify_done
    ldi64 r11, var_dict_index_count
    ldn r0, r11
    ldi64 r11, var_dict_index_notify_count
    ldn r7, r11
    cmp r0, r7
    lbrcc .dict_notify_done    ; count < armed count
    ldi r0, 0
    ldi64 r11, var_dict_index_notify_xt
    str r11, r0               ; disarm before the callback can re-arm
    ldi64 r11, var_dict_index_notify_count
    str r11, r0
    mov r11, r1
    call.l r11
.dict_notify_done:
    ret.l

; =====================================================================
;  Entry → Code address
; =====================================================================
; Entry layout: [link:8][flags+len:1][name:N][padding to 2-align][code…]
; We align to 2 bytes because the smallest instruction is 1 byte and
; ldi64 trampoline is 13 bytes; no strict alignment is needed.
; Actually let's keep it simple: skip link(8)+flags(1)+name(N), then
; round up to even address so ldi64 encoding is clean.

entry_to_code:
    mov r11, r9
    addi r11, 8               ; skip link
    ld.b r0, r11              ; flags+len
    andi r0, 0x7F
    addi r11, 1               ; skip flags byte
    add r11, r0               ; skip name
    ; No alignment needed — Megapad-64 is byte-addressable
    mov r9, r11
    ret.l

; =====================================================================
;  Number Parsing
; =====================================================================
; parse_number: word at R9 (len R12) → R1=value, R0=1/0 success.
; Handles '-' prefix and '0x' prefix.  Uses var_base otherwise.

parse_number:
    ldi r1, 0                 ; accumulator
    ldi r0, 0                 ; sign
    mov r11, r9
    mov r13, r12

    cmpi r13, 0
    lbreq pn_fail

    ; Check '-'
    ld.b r7, r11
    cmpi r7, 0x2D
    brne pn_no_neg
    ldi r0, 1
    inc r11
    dec r13
    cmpi r13, 0
    lbreq pn_fail
pn_no_neg:

    ; Save sign on data stack
    subi r14, 8
    str r14, r0

    ; Check '0x' / '0X'
    cmpi r13, 2
    lbrcc pn_base             ; <2 chars → use BASE
    ld.b r7, r11
    cmpi r7, 0x30
    lbrne pn_base
    mov r7, r11
    inc r7
    ld.b r7, r7
    cmpi r7, 0x78
    breq pn_hex_prefix
    cmpi r7, 0x58
    breq pn_hex_prefix
    lbr pn_base

pn_hex_prefix:
    addi r11, 2
    subi r13, 2
    cmpi r13, 0
    lbreq pn_pop_fail
    ldi r1, 0

pn_hex_loop:
    cmpi r13, 0
    lbreq pn_pop_done
    ld.b r7, r11
    ; '0'-'9'
    subi r7, 0x30
    cmpi r7, 10
    brcc pn_hex_ok
    ; 'A'-'F'
    addi r7, 0x30
    subi r7, 0x41
    cmpi r7, 6
    brcs pn_hex_lc
    addi r7, 10
    br pn_hex_ok
pn_hex_lc:
    addi r7, 0x41
    subi r7, 0x61
    cmpi r7, 6
    lbrcs pn_pop_fail
    addi r7, 10
pn_hex_ok:
    lsli r1, 4
    add r1, r7
    inc r11
    dec r13
    br pn_hex_loop

pn_base:
    ; Parse using BASE
    ldi r1, 0
    ldi64 r0, var_base
    ldn r0, r0                ; R0 = BASE

pn_b_loop:
    cmpi r13, 0
    lbreq pn_pop_done
    ld.b r7, r11
    ; '0'-'9'
    subi r7, 0x30
    cmpi r7, 10
    brcc pn_b_digit
    ; 'A'-'Z'
    addi r7, 0x30
    subi r7, 0x41
    cmpi r7, 26
    brcs pn_b_lc
    addi r7, 10
    lbr pn_b_range
pn_b_lc:
    addi r7, 0x41
    subi r7, 0x61
    cmpi r7, 26
    lbrcs pn_pop_fail
    addi r7, 10
pn_b_range:
    ; digit < base?
    cmp r7, r0
    lbreq pn_pop_fail
    lbrgt pn_pop_fail
pn_b_digit:
    ; also check digit < base for 0-9 path
    cmp r7, r0
    lbreq pn_pop_fail
    lbrgt pn_pop_fail
    mul r1, r0
    add r1, r7
    inc r11
    dec r13
    br pn_b_loop

pn_pop_done:
    ; Pop sign and apply
    ldn r0, r14
    addi r14, 8
    cmpi r0, 0
    breq pn_ok
    neg r1, r1
pn_ok:
    ldi r0, 1
    ret.l

pn_pop_fail:
    ldn r0, r14
    addi r14, 8
pn_fail:
    ldi r0, 0
    ret.l

; =====================================================================
;  Number Printing
; =====================================================================

; print_number: signed 64-bit in R1 using BASE.
print_number:
    ; Check sign (bit 63)
    mov r13, r1
    mov r7, r1
    lsri r7, 8
    lsri r7, 8
    lsri r7, 8
    lsri r7, 8
    lsri r7, 8
    lsri r7, 8
    lsri r7, 8
    andi r7, 0x80
    cmpi r7, 0
    breq pnum_pos
    ; Negative
    ldi r1, 0x2D
    sep  r4
    neg r13, r13
pnum_pos:
    mov r1, r13
    ; fall through to print_unsigned

; print_unsigned: unsigned 64-bit in R1 using BASE.
print_unsigned:
    ldi64 r11, var_base
    ldn r11, r11              ; base
    ldi r12, 0                ; digit count

pu_div:
    udiv r1, r11              ; R1 = quot, R0 = rem
    ; Convert rem to ASCII
    cmpi r0, 10
    brcc pu_num               ; carry clear = R0 < 10
    addi r0, 0x37             ; R0 >= 10: 'A'-10 = 0x37 + digit
    br pu_push
pu_num:
    addi r0, 0x30             ; R0 < 10: '0' = 0x30 + digit
pu_push:
    subi r14, 8
    str r14, r0
    inc r12
    cmpi r1, 0
    brne pu_div

    ; Print digits (reverse order on stack)
pu_emit:
    cmpi r12, 0
    breq pu_done
    ldn r1, r14
    addi r14, 8
    sep  r4
    dec r12
    br pu_emit
pu_done:
    ret.l

; =====================================================================
;  Forth Words — Stack
; =====================================================================

; DUP ( a -- a a )
w_dup:
    ldn r1, r14
    subi r14, 8
    str r14, r1
    ret.l

; DROP ( a -- )
w_drop:
    addi r14, 8
    ret.l

; SWAP ( a b -- b a )
w_swap:
    ldn r1, r14
    mov r11, r14
    addi r11, 8
    ldn r0, r11
    str r14, r0
    str r11, r1
    ret.l

; OVER ( a b -- a b a )
w_over:
    mov r11, r14
    addi r11, 8
    ldn r1, r11
    subi r14, 8
    str r14, r1
    ret.l

; ROT ( a b c -- b c a )
w_rot:
    ldn r1, r14               ; c
    mov r11, r14
    addi r11, 8
    ldn r0, r11               ; b
    mov r7, r14
    addi r7, 16
    ldn r13, r7               ; a
    str r14, r13              ; TOS=a
    str r11, r1               ; NOS=c
    str r7, r0                ; 3rd=b
    ret.l

; NIP ( a b -- b )
w_nip:
    ldn r1, r14
    addi r14, 8
    str r14, r1
    ret.l

; TUCK ( a b -- b a b )
w_tuck:
    ldn r1, r14               ; b
    mov r11, r14
    addi r11, 8
    ldn r0, r11               ; a
    str r11, r1
    str r14, r0
    subi r14, 8
    str r14, r1
    ret.l

; 2DUP ( a b -- a b a b )
w_2dup:
    ldn r1, r14               ; b
    mov r11, r14
    addi r11, 8
    ldn r0, r11               ; a
    subi r14, 8
    str r14, r0
    subi r14, 8
    str r14, r1
    ret.l

; 2DROP ( a b -- )
w_2drop:
    addi r14, 16
    ret.l

; DEPTH ( -- n )
w_depth:
    csrr r1, 0x28                 ; DS_TOP = empty DSP for this context
    sub r1, r14
    lsri r1, 3
    subi r14, 8
    str r14, r1
    ret.l

; SP@ ( -- addr )  push current data stack pointer
w_sp_fetch:
    mov r1, r14
    subi r14, 8
    str r14, r1
    ret.l

; SP! (IMMEDIATE) — compile inline: set data stack pointer from TOS
;   Emits:  ldn r14, r14  (50 EE)
;   Total = 2 bytes
w_sp_store:
    ldi r1, 0x50
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0xEE
    ldi64 r11, compile_byte
    call.l r11
    ret.l

; RP@ ( -- addr )  push current return stack pointer
;   Adjusts +16 to compensate for the double call.l overhead:
;   the dictionary trampoline does `ldi64 r11, w_rp_fetch; call.l r11`
;   and the caller's compiled code does `ldi64 r11, xt; call.l r11`,
;   so two return addresses sit on r15 before we read it.
w_rp_fetch:
    mov r1, r15
    addi r1, 16               ; compensate for 2× call.l (trampoline + caller)
    subi r14, 8
    str r14, r1
    ret.l

; RP! (IMMEDIATE) — compile inline: set return stack pointer from TOS
;   Emits:  ldn r15, r14  (50 FE)
;           addi r14, 8   (62 E0 08)
;   Total = 5 bytes
w_rp_store:
    ldi r1, 0x50
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0xFE
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x62
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0xE0
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x08
    ldi64 r11, compile_byte
    call.l r11
    ret.l

; PICK ( n -- x )
w_pick:
    ldn r1, r14
    addi r14, 8
    lsli r1, 3
    mov r11, r14
    add r11, r1
    ldn r1, r11
    subi r14, 8
    str r14, r1
    ret.l

; ROLL ( xu xu-1 ... x0 u -- xu-1 ... x0 xu )
;   Remove the u-th stack item and place it on top.
;   0 ROLL = no-op, 1 ROLL = SWAP, 2 ROLL = ROT.
w_roll:
    ldn r1, r14               ; R1 = u
    addi r14, 8               ; pop u
    cmpi r1, 0
    breq w_roll_done           ; 0 ROLL = no-op
    ; R11 = address of xu on the stack: r14 + u*8
    mov r7, r1
    lsli r7, 3                ; R7 = u * 8
    mov r11, r14
    add r11, r7               ; R11 → xu
    ldn r0, r11               ; R0 = xu (the item to bring to top)
    ; Shift items down: slot[i+1] ← slot[i], for i = u-1 .. 0
w_roll_shift:
    mov r12, r11
    subi r12, 8               ; R12 → slot above
    ldn r13, r12              ; load upper slot
    str r11, r13              ; store into current slot
    mov r11, r12
    dec r1
    cmpi r1, 0
    brne w_roll_shift
    ; Store saved xu on TOS
    str r14, r0
w_roll_done:
    ret.l

; =====================================================================
;  Forth Words — Arithmetic
; =====================================================================

; + ( a b -- a+b )
w_plus:
    ldn r1, r14
    addi r14, 8
    ldn r0, r14
    add r0, r1
    str r14, r0
    ret.l

; - ( a b -- a-b )
w_minus:
    ldn r1, r14
    addi r14, 8
    ldn r0, r14
    sub r0, r1
    str r14, r0
    ret.l

; * ( a b -- a*b )
w_star:
    ldn r1, r14
    addi r14, 8
    ldn r0, r14
    mul r0, r1
    str r14, r0
    ret.l

; UM* ( u1 u2 -- ud-lo ud-hi )
;   Standard unsigned widening multiply.  The ISA already provides both
;   halves; keeping the pair in BIOS gives high-level multi-precision code a
;   portable Forth surface without exposing instruction encoding details.
w_um_star:
    ldn r1, r14               ; u2
    addi r14, 8
    ldn r7, r14               ; u1
    mov r0, r7
    umul r0, r1               ; low 64 bits
    mov r11, r7
    umulh r11, r1             ; high 64 bits
    str r14, r0               ; deeper cell = low half
    subi r14, 8
    str r14, r11              ; top cell = high half
    ret.l

; / ( a b -- quot )  signed
;   Note: div Rd,Rs puts quotient in Rd and remainder in R0.
;   When Rd=R0, the remainder overwrites the quotient.  So we use R7
;   as the dividend register to avoid the conflict.
w_slash:
    ldn r1, r14
    addi r14, 8
    ldn r7, r14
    div r7, r1
    str r14, r7
    ret.l

; MOD ( a b -- rem )  signed
w_mod:
    ldn r1, r14
    addi r14, 8
    ldn r0, r14
    mod r0, r1
    str r14, r0
    ret.l

; /MOD ( a b -- rem quot )
w_slashmod:
    ldn r1, r14               ; b
    addi r14, 8
    ldn r7, r14               ; a
    mov r0, r7
    div r7, r1                ; r7=quot, r0=rem (per ISA: R0 gets rem)
    str r14, r0               ; NOS = rem
    subi r14, 8
    str r14, r7               ; TOS = quot
    ret.l

; NEGATE ( n -- -n )
w_negate:
    ldn r1, r14
    neg r1, r1
    str r14, r1
    ret.l

; ABS ( n -- |n| )
w_abs:
    ldn r1, r14
    mov r0, r1
    lsri r0, 8
    lsri r0, 8
    lsri r0, 8
    lsri r0, 8
    lsri r0, 8
    lsri r0, 8
    lsri r0, 8
    andi r0, 0x80
    cmpi r0, 0
    breq w_abs_ok
    neg r1, r1
    str r14, r1
w_abs_ok:
    ret.l

; 1+ ( n -- n+1 )
w_1plus:
    ldn r1, r14
    inc r1
    str r14, r1
    ret.l

; 1- ( n -- n-1 )
w_1minus:
    ldn r1, r14
    dec r1
    str r14, r1
    ret.l

; =====================================================================
;  Forth Words — Logic & Comparison
; =====================================================================

; AND ( a b -- a&b )
w_and:
    ldn r1, r14
    addi r14, 8
    ldn r0, r14
    and r0, r1
    str r14, r0
    ret.l

; OR ( a b -- a|b )
w_or:
    ldn r1, r14
    addi r14, 8
    ldn r0, r14
    or r0, r1
    str r14, r0
    ret.l

; XOR ( a b -- a^b )
w_xor:
    ldn r1, r14
    addi r14, 8
    ldn r0, r14
    xor r0, r1
    str r14, r0
    ret.l

; INVERT ( a -- ~a )
w_invert:
    ldn r1, r14
    not r1, r1
    str r14, r1
    ret.l

; LSHIFT ( a n -- a<<n )
w_lshift:
    ldn r1, r14
    addi r14, 8
    ldn r0, r14
    shl r0, r1
    str r14, r0
    ret.l

; RSHIFT ( a n -- a>>n )
w_rshift:
    ldn r1, r14
    addi r14, 8
    ldn r0, r14
    shr r0, r1
    str r14, r0
    ret.l

; =====================================================================
;  Forth Words — Bitfield ALU
; =====================================================================

; POPCNT ( x -- n )  population count
w_popcnt:
    ldn r1, r14
    popcnt r0, r1
    str r14, r0
    ret.l

; CLZ ( x -- n )  count leading zeros
w_clz:
    ldn r1, r14
    clz r0, r1
    str r14, r0
    ret.l

; CTZ ( x -- n )  count trailing zeros
w_ctz:
    ldn r1, r14
    ctz r0, r1
    str r14, r0
    ret.l

; BITREV ( x -- x' )  reverse all 64 bits
w_bitrev:
    ldn r1, r14
    bitrev r0, r1
    str r14, r0
    ret.l

; BSWAP ( x -- x' )  byte-swap (endian reverse)
w_bswap:
    ldn r1, r14
    bswap r0, r1
    str r14, r0
    ret.l

; NTOH ( x -- x' )  network-to-host 64-bit byte order
w_ntoh:
    ldn r1, r14
    bswap r0, r1
    str r14, r0
    ret.l

; NTOH32 ( x -- x' )  network-to-host 32-bit
w_ntoh32:
    ldn r1, r14
    bswap r0, r1
    ldi r7, 32
    shr r0, r7
    str r14, r0
    ret.l

; NTOH16 ( x -- x' )  network-to-host 16-bit
w_ntoh16:
    ldn r1, r14
    bswap r0, r1
    ldi r7, 48
    shr r0, r7
    str r14, r0
    ret.l

; POOL-ALLOC ( bitmap -- bitmap' index )
;   Find lowest free (0) bit via CTZ(~bitmap), set it, push updated bitmap
;   and index.  Aborts if bitmap = all ones (pool full).
w_pool_alloc:
    ldn r0, r14               ; bitmap
    not r1, r0                ; free-mask = ~bitmap
    cmpi r1, 0
    breq w_pool_alloc_full
    ctz r7, r1                ; index = CTZ(free-mask)
    ldi r1, 1
    shl r1, r7                ; bit = 1 << index
    or r0, r1                 ; bitmap' = bitmap | bit
    str r14, r0               ; overwrite TOS with bitmap'
    subi r14, 8
    str r14, r7               ; push index
    ret.l
w_pool_alloc_full:
    ldi64 r10, pool_full_msg
    ldi64 r11, print_str
    call.l r11
    ldi64 r11, w_abort
    call.l r11                ; ABORT — clear stacks, return to REPL
    ret.l
pool_full_msg:
    .ascii "pool full"
    .db 0

; POOL-FREE ( bitmap index -- bitmap' )
;   Clear bit at index, return updated bitmap.
w_pool_free:
    ldn r7, r14               ; index
    addi r14, 8
    ldn r0, r14               ; bitmap
    ldi r1, 1
    shl r1, r7                ; bit = 1 << index
    not r1, r1                ; mask = ~bit
    and r0, r1                ; bitmap' = bitmap & ~bit
    str r14, r0
    ret.l

; POOL-COUNT ( bitmap -- n )  count allocated slots
w_pool_count:
    ldn r1, r14
    popcnt r0, r1
    str r14, r0
    ret.l

; = ( a b -- flag )  TRUE = -1
w_equal:
    ldn r1, r14
    addi r14, 8
    ldn r0, r14
    cmp r0, r1
    ldi r0, 0
    brne w_eq_z
    ldi64 r0, 0xFFFFFFFFFFFFFFFF
w_eq_z:
    str r14, r0
    ret.l

; < ( a b -- flag ) signed less-than
w_less:
    ldn r1, r14               ; b
    addi r14, 8
    ldn r0, r14               ; a
    cmp r0, r1
    ; signed less: N xor V after CMP
    ldi r0, 0
    csrr r0, 0x00             ; FLAGS
    mov r7, r0
    lsri r7, 2
    andi r7, 0x01             ; N
    mov r11, r0
    lsri r11, 3
    andi r11, 0x01            ; V
    xor r7, r11               ; N^V=1 ⇒ a < b
    ldi r0, 0
    cmpi r7, 0
    breq w_lt_z
    ldi64 r0, 0xFFFFFFFFFFFFFFFF
w_lt_z:
    str r14, r0
    ret.l

; > ( a b -- flag ) signed greater-than
w_greater:
    ldn r1, r14               ; b
    addi r14, 8
    ldn r0, r14               ; a
    cmp r0, r1
    ldi r0, 0
    csrr r0, 0x00             ; FLAGS: Z=0, N=2, V=3, G=5
    mov r7, r0
    andi r7, 0x01             ; Z
    cmpi r7, 0
    brne w_gt_z               ; equal → false

    mov r7, r0
    lsri r7, 2
    andi r7, 0x01             ; N
    mov r11, r0
    lsri r11, 3
    andi r11, 0x01            ; V
    xor r7, r11
    ; N^V = 0 and Z=0 → greater
    cmpi r7, 0
    brne w_gt_z
    ldi64 r0, 0xFFFFFFFFFFFFFFFF
    str r14, r0
    ret.l
w_gt_z:
    ldi r0, 0
    str r14, r0
    ret.l

; 0= ( n -- flag )
w_0eq:
    ldn r1, r14
    ldi r0, 0
    cmpi r1, 0
    brne w_0eq_z
    ldi64 r0, 0xFFFFFFFFFFFFFFFF
w_0eq_z:
    str r14, r0
    ret.l

; 0< ( n -- flag )
w_0lt:
    ldn r1, r14
    mov r0, r1
    lsri r0, 8
    lsri r0, 8
    lsri r0, 8
    lsri r0, 8
    lsri r0, 8
    lsri r0, 8
    lsri r0, 8
    andi r0, 0x80
    ldi r1, 0
    cmpi r0, 0
    breq w_0lt_z
    ldi64 r1, 0xFFFFFFFFFFFFFFFF
w_0lt_z:
    str r14, r1
    ret.l

; =====================================================================
;  Forth Words — Memory
; =====================================================================

; @ ( addr -- val )
w_fetch:
    ldn r1, r14
    ldn r0, r1
    str r14, r0
    ret.l

; ! ( val addr -- )
w_store:
    ldn r1, r14               ; addr
    addi r14, 8
    ldn r0, r14               ; val
    addi r14, 8
    str r1, r0
    ret.l

; C@ ( addr -- byte )
w_cfetch:
    ldn r1, r14
    ld.b r0, r1
    str r14, r0
    ret.l

; C! ( byte addr -- )
w_cstore:
    ldn r1, r14
    addi r14, 8
    ldn r0, r14
    addi r14, 8
    st.b r1, r0
    ret.l

; ON ( addr -- )  Store TRUE (-1) at addr
w_on:
    ldn r1, r14               ; addr
    addi r14, 8
    ldi r0, 0
    dec r0                    ; r0 = -1 (TRUE)
    str r1, r0
    ret.l

; 2! ( x1 x2 addr -- )  Store cell pair: x2 at addr, x1 at addr+8
w_2store:
    ldn r1, r14               ; addr
    addi r14, 8
    ldn r0, r14               ; x2
    addi r14, 8
    str r1, r0                ; [addr] = x2
    ldn r0, r14               ; x1
    addi r14, 8
    addi r1, 8
    str r1, r0                ; [addr+8] = x1
    ret.l

; 2@ ( addr -- x1 x2 )  Fetch cell pair: x2 from addr, x1 from addr+8
w_2fetch:
    ldn r1, r14               ; addr
    addi r1, 8
    ldn r0, r1                ; x1 = [addr+8]
    str r14, r0               ; overwrite addr slot with x1
    subi r1, 8
    ldn r0, r1                ; x2 = [addr]
    subi r14, 8
    str r14, r0               ; push x2 on top
    ret.l

; HERE ( -- addr )
w_here:
    ldi64 r11, var_here
    ldn r1, r11
    subi r14, 8
    str r14, r1
    ret.l

; Dictionary write preflight.
;
; Input:
;   R0 = first byte that would be written (normally current HERE)
;   R7 = exact positive byte count
; Preserves R0/R1/R7/R9/R10/R12/R13 and clobbers R11 only on success.
;
; Active bounds are the inclusive base and exclusive limit installed by
; DICT-BOUNDS!.  Prove size <= limit-start by subtraction, so a wrapping
; start+size can never pass.  With bounds disabled, retain the Bank-0
; dictionary/data-stack margin and reject unbounded external-memory writes.
dict_preflight:
    ldi64 r11, var_dict_limit
    ldn r11, r11
    cmpi r11, 0
    breq .dict_preflight_bank0

    ; start must be inside [base, limit]
    ldi64 r11, var_dict_base
    ldn r11, r11
    cmp r0, r11
    lbrcc dict_fault           ; start < base
    ldi64 r11, var_dict_limit
    ldn r11, r11
    cmp r11, r0
    lbrcc dict_fault           ; limit < start

    ; Exact fit is valid: requested bytes may equal limit-start.
    sub r11, r0
    cmp r11, r7
    lbrcc dict_fault           ; remaining < requested
    ret.l

.dict_preflight_bank0:
    ; External dictionary writes are never unbounded.  KDOS must install the
    ; userland interval before moving HERE into it.
    cmp r2, r0
    lbrle dict_fault           ; start >= ram_size

    ; Require start+size+256 <= DSP without forming either potentially
    ; wrapping sum.
    ; ADDI/SUBI carry signed 8-bit immediates, so form the 256-byte
    ; ceiling in exact encodable chunks after proving the subtraction cannot
    ; underflow.
    mov r11, r14
    lsri r11, 8
    cmpi r11, 0
    lbreq dict_fault           ; DSP is below the required margin
    mov r11, r14
    subi r11, 127
    subi r11, 127
    subi r11, 2
    cmp r11, r0
    lbrcc dict_fault           ; margin end < start
    sub r11, r0
    cmp r11, r7
    lbrcc dict_fault           ; margin remaining < requested
    ; Raise core 0 foreground DS_FLOOR to at least start + size + STACK_RESERVE
    ; (128 bytes).  Only raises, so late Bank-0 writes never lower KDOS's heap
    ; floor.  Preserves all caller registers except R11.
    mov r11, r0
    add r11, r7
    addi r11, 64
    addi r11, 64
.dict_pf_raise_floor:
    subi r15, 8
    str r15, r0
    ldi64 r0, var_fg_ds_floor
    ldn r0, r0
    cmp r11, r0
    brle .dict_pf_floor_done
    ldi64 r0, var_fg_ds_floor
    str r0, r11
    csrr r0, 0x20
    cmpi r0, 0
    brne .dict_pf_floor_done
    ldi64 r0, var_task_active
    ldn r0, r0
    cmpi r0, 0
    brne .dict_pf_floor_done
    mov r0, r11
    csrw 0x27, r0
.dict_pf_floor_done:
    ldn r0, r15
    addi r15, 8
    ret.l

; Validate an ALLOT target.  R0 is the proposed new HERE.  Active external
; bounds accept either growth or rollback inside the interval.  With bounds
; disabled, HERE must remain in guarded Bank 0.
dict_target_preflight:
    ldi64 r11, var_dict_limit
    ldn r11, r11
    cmpi r11, 0
    breq .dict_target_bank0
    ldi64 r11, var_dict_base
    ldn r11, r11
    cmp r0, r11
    lbrcc dict_fault           ; target < base
    ldi64 r11, var_dict_limit
    ldn r11, r11
    cmp r11, r0
    lbrcc dict_fault           ; limit < target
    ret.l

.dict_target_bank0:
    cmp r2, r0
    lbrle dict_fault           ; target >= ram_size
    mov r11, r14
    lsri r11, 8
    cmpi r11, 0
    lbreq dict_fault           ; DSP is below the required margin
    mov r11, r14
    subi r11, 127
    subi r11, 127
    subi r11, 2
    cmp r11, r0
    lbrcc dict_fault           ; target above guarded Bank-0 ceiling
    mov r11, r0
    addi r11, 64
    addi r11, 64
    lbr .dict_pf_raise_floor

; A configured KDOS callback may THROW through a surrounding CATCH.  If no
; callback is installed, or if a broken callback returns, preserve the BIOS
; fail-closed diagnostic/ABORT behaviour.
dict_fault:
    ldi64 r11, var_dict_fault_xt
    ldn r11, r11
    cmpi r11, 0
    breq .dict_fault_abort
    call.l r11
.dict_fault_abort:
    ldi64 r10, str_dict_overflow
    ldi64 r11, print_str
    call.l r11
    ldi64 r11, w_abort
    call.l r11
    halt

; DICT-BOUNDS! ( base limit -- )
; Install one external dictionary interval.  0 0 is the disabled state.
; Invalid or wrapping intervals fail before either published cell changes.
w_dict_bounds_store:
    ldn r1, r14               ; exclusive limit
    addi r14, 8
    ldn r7, r14               ; inclusive base
    addi r14, 8

    cmpi r1, 0
    brne .dict_bounds_nonzero
    cmpi r7, 0
    lbrne dict_fault
    lbr w_dict_bounds_off

.dict_bounds_nonzero:
    cmpi r7, 0
    lbreq dict_fault
    cmp r1, r7
    lbrle dict_fault           ; require limit > base

    ; The complete interval must lie inside the advertised external RAM.
    ldi64 r11, 0xFFFF_FF00_0000_0338
    ldn r9, r11               ; external-memory base
    cmp r7, r9
    lbrcc dict_fault           ; base < external-memory base
    mov r12, r9               ; preserve base for wrap proof
    ldi64 r11, 0xFFFF_FF00_0000_0340
    ldn r0, r11               ; external-memory size
    cmpi r0, 0
    lbreq dict_fault
    add r9, r0                ; exclusive external-memory end
    cmp r9, r12
    lbrcc dict_fault           ; base+size wrapped
    cmp r9, r1
    lbrcc dict_fault           ; external-memory end < limit

.dict_bounds_publish:
    ; Clear the active marker before changing the base.  Any asynchronous
    ; dictionary writer during publication therefore encounters the disabled
    ; external-memory guard instead of a torn interval.
    ldi r0, 0
    ldi64 r11, var_dict_limit
    str r11, r0
    ldi64 r11, var_dict_base
    str r11, r7
    ldi64 r11, var_dict_limit
    str r11, r1
    ret.l

; DICT-BOUNDS-OFF ( -- )
w_dict_bounds_off:
    ldi r1, 0
    ; Limit is the active marker: clear it first so a concurrent preflight
    ; fails closed while HERE still names external memory.
    ldi64 r11, var_dict_limit
    str r11, r1
    ldi64 r11, var_dict_base
    str r11, r1
    ret.l

; DICT-BASE@ / DICT-LIMIT@ expose the active interval for diagnostics.
w_dict_base_fetch:
    ldi64 r11, var_dict_base
    ldn r1, r11
    subi r14, 8
    str r14, r1
    ret.l

w_dict_limit_fetch:
    ldi64 r11, var_dict_limit
    ldn r1, r11
    subi r14, 8
    str r14, r1
    ret.l

; DICT-MACHINE-CODE? ( -- flag )
; True when the words compiled into this dictionary are MP64 machine code.
; This BIOS compiles every definition to machine code and runs it, so the
; answer here is always true: a dictionary image of machine code can be built
; from this dictionary and run in it.  A Forth system that keeps its
; definitions in another form answers false.
w_dict_machine_code_q:
    ldi r1, 0
    dec r1                    ; canonical true, all 64 bits set
    subi r14, 8
    str r14, r1
    ret.l

; DICT-FAULT-XT! ( xt -- )
w_dict_fault_xt_store:
    ldn r1, r14
    addi r14, 8
    ldi64 r11, var_dict_fault_xt
    str r11, r1
    ret.l

; FAULT-XT! ( xt -- )
; Install the instruction-fault callback; 0 removes it.  See fault_report.
w_fault_xt_store:
    ldn r1, r14
    addi r14, 8
    ldi64 r11, var_fault_xt
    str r11, r1
    ret.l

; QUIT-XT! ( xt -- )
; Install the callback QUIT runs once it has reset the return stack; 0
; removes it.  The callback takes and leaves nothing.  See forth_quit.
w_quit_xt_store:
    ldn r1, r14
    addi r14, 8
    ldi64 r11, var_quit_xt
    str r11, r1
    ret.l

; SCAN ( c-addr u char -- c-addr' u' )
; Step past the bytes of the string that differ from char.  c-addr' u' is
; the rest of the string from the first char on, or the string's end with
; u' zero when it holds none.  A count of zero or less leaves the string
; as it is.
w_scan:
    ldn r13, r14              ; char
    addi r14, 8
    andi r13, 0xFF
    ldn r12, r14              ; u
    mov r11, r14
    addi r11, 8
    ldn r9, r11               ; c-addr
    cmpi r12, 0
    breq w_scan_done
    lbrmi w_scan_done
w_scan_loop:
    ld.b r0, r9
    cmp r0, r13
    breq w_scan_done
    inc r9
    dec r12
    cmpi r12, 0
    brne w_scan_loop
w_scan_done:
    str r14, r12              ; u'
    mov r11, r14
    addi r11, 8
    str r11, r9               ; c-addr'
    ret.l

; DICT-INDEX! ( base slots -- status )
;   status 0: disabled, or installed and authoritative
;   status 1: invalid arguments; the previous binding is unchanged
;   status 2: installed, but rebuild saturated and is non-authoritative
; 0 0 disables the binding.  Otherwise base must be 16-byte aligned, slots
; must be a nonzero power of two, and the complete slots*16 span must fit in
; advertised external RAM without wrapping.
w_dict_index_store:
    ldn r12, r14              ; slots
    mov r11, r14
    addi r11, 8
    ldn r7, r11               ; base

    cmpi r12, 0
    lbrne .dict_index_nonzero
    cmpi r7, 0
    lbrne .dict_index_invalid

    ; Disable publication before clearing the retained diagnostics.
    ldi64 r11, dict_epoch_begin
    call.l r11
    ldi r1, 0
    ldi64 r11, var_dict_index_flags
    str r11, r1
    ldi64 r11, var_dict_index_base
    str r11, r1
    ldi64 r11, var_dict_index_slots
    str r11, r1
    ldi64 r11, var_dict_index_count
    str r11, r1
    ldi r0, 0
    ldi64 r11, dict_epoch_end
    call.l r11
    lbr .dict_index_return

.dict_index_nonzero:
    cmpi r7, 0
    lbreq .dict_index_invalid
    mov r0, r7
    andi r0, 0x0F
    cmpi r0, 0
    lbrne .dict_index_invalid  ; base must be 16-byte aligned

    ; Power-of-two slot count.
    mov r0, r12
    subi r0, 1
    mov r1, r12
    and r1, r0
    cmpi r1, 0
    lbrne .dict_index_invalid

    ; Form slots*16 and prove that the shift did not discard high bits.
    mov r10, r12
    lsli r10, 4
    mov r0, r10
    lsri r0, 4
    cmp r0, r12
    lbrne .dict_index_invalid
    mov r13, r7
    add r13, r10              ; exclusive requested end
    cmp r13, r7
    lbrcc .dict_index_invalid ; base+span wrapped

    ; The complete span must be contained by advertised external memory.
    ldi64 r11, 0xFFFF_FF00_0000_0338
    ldn r9, r11               ; external-memory base
    cmp r7, r9
    lbrcc .dict_index_invalid ; requested base < external-memory base
    mov r10, r9
    ldi64 r11, 0xFFFF_FF00_0000_0340
    ldn r0, r11               ; external-memory size
    cmpi r0, 0
    lbreq .dict_index_invalid
    add r9, r0                ; exclusive external-memory end
    cmp r9, r10
    lbrcc .dict_index_invalid ; advertised base+size wrapped
    cmp r9, r13
    lbrcc .dict_index_invalid ; external-memory end < requested end

    ; Disable the old binding before exposing the new base/geometry.  BUILDING
    ; remains non-authoritative until the complete newest-to-oldest rebuild.
    ldi64 r11, dict_epoch_begin
    call.l r11
    ldi r1, 0
    ldi64 r11, var_dict_index_flags
    str r11, r1
    ldi64 r11, var_dict_index_base
    str r11, r7
    ldi64 r11, var_dict_index_slots
    str r11, r12
    ldi64 r11, var_dict_index_count
    str r11, r1
    ldi r1, 0x05              ; BOUND | BUILDING
    ldi64 r11, var_dict_index_flags
    str r11, r1
    ldi64 r11, dict_index_rebuild
    call.l r11                ; R0=0 complete, 2 saturated
    ldi64 r11, dict_epoch_end
    call.l r11
    lbr .dict_index_return

.dict_index_invalid:
    ldi r0, 1
.dict_index_return:
    addi r14, 8               ; consume slots, replace base with status
    str r14, r0
    ret.l

; DICT-INDEX@ ( -- base slots count flags )
w_dict_index_fetch:
    ldi64 r11, var_dict_index_base
    ldn r1, r11
    subi r14, 8
    str r14, r1
    ldi64 r11, var_dict_index_slots
    ldn r1, r11
    subi r14, 8
    str r14, r1
    ldi64 r11, var_dict_index_count
    ldn r1, r11
    subi r14, 8
    str r14, r1
    ldi64 r11, var_dict_index_flags
    ldn r1, r11
    subi r14, 8
    str r14, r1
    ret.l

; DICT-INDEX-NOTIFY! ( count xt -- )
;   Arm one notification.  After the first named definition or LATEST! that
;   leaves the index count at or above count, the BIOS disarms and calls
;   xt ( -- ) as that operation's final step.  An xt of zero disarms.  The
;   BIOS holds no policy: the owner of the index storage chooses when to be
;   told and what to do, such as binding a larger table with DICT-INDEX!.
w_dict_index_notify_store:
    ldn r1, r14               ; xt
    addi r14, 8
    ldn r0, r14               ; count
    addi r14, 8
    ldi64 r11, var_dict_index_notify_count
    str r11, r0
    ldi64 r11, var_dict_index_notify_xt
    str r11, r1
    ret.l

; Validate one linked dictionary header before following it.  R9 is the entry
; address and R0 returns its link.  A header may live in any advertised
; readable physical-memory window, but its complete link/flags/name span must
; fit within one window and linked entries must have a non-empty name.  Preserve
; the proposed LATEST and both cycle-walk cursors used by w_latest_store.
dict_chain_node_link:
    subi r15, 24
    str r15, r7
    mov r11, r15
    addi r11, 8
    str r11, r10
    addi r11, 8
    str r11, r13

    ; First prove that link and flags/length are readable before inspecting
    ; either field.  disk_dma_span_status accepts Bank 0 plus advertised XMEM,
    ; HBW, and VRAM and rejects wrapping or cross-window spans.
    ldi r10, 9
    ldi64 r11, disk_dma_span_status
    call.l r11
    cmpi r0, 0
    lbrne dict_fault

    mov r11, r9
    addi r11, 8
    ld.b r1, r11
    andi r1, 0x7F
    cmpi r1, 0
    lbreq dict_fault

    ; Then prove the exact header, rather than a worst-case 136-byte span, so
    ; a short valid header at the end of a physical window remains accepted.
    mov r10, r1
    addi r10, 9
    ldi64 r11, disk_dma_span_status
    call.l r11
    cmpi r0, 0
    lbrne dict_fault
    ldn r0, r9

    mov r11, r15
    addi r11, 16
    ldn r13, r11
    subi r11, 8
    ldn r10, r11
    ldn r7, r15
    addi r15, 24
    ret.l

; LATEST! ( entry -- )
; Preserve the historical one-cell dictionary-head setter ABI while making
; every successful publication coherent with both acceleration layers.  The
; caller may supply any valid terminating chain: an ancestor (hide/rollback),
; a newly linked prefix (image splice), or an otherwise independent chain.
; HERE is deliberately neither validated against nor changed with this API;
; callers that restore allocation state must use DICT-ROLLBACK instead.
w_latest_store:
    ldn r7, r14               ; proposed dictionary head (zero is empty)
    mov r13, r7               ; tortoise validates every retained node
    mov r10, r7               ; hare proves that the chain terminates

.latest_store_validate:
    cmpi r13, 0
    lbreq .latest_store_valid
    mov r9, r13
    ldi64 r11, dict_chain_node_link
    call.l r11
    mov r13, r0

    cmpi r10, 0
    lbreq .latest_store_validate
    mov r9, r10
    ldi64 r11, dict_chain_node_link
    call.l r11
    mov r10, r0
    cmpi r10, 0
    lbreq .latest_store_validate
    mov r9, r10
    ldi64 r11, dict_chain_node_link
    call.l r11
    mov r10, r0

    cmpi r13, 0
    lbreq .latest_store_validate
    cmp r13, r10
    lbreq dict_fault           ; proposed dictionary chain is cyclic
    lbr .latest_store_validate

.latest_store_valid:
    addi r14, 8               ; consume only after validation succeeds
    ldi64 r11, var_dict_unlinks
    ldn r1, r11
    inc r1
    str r11, r1               ; a replay under way must not trust its slots
    ldi64 r11, dict_epoch_begin
    call.l r11

    ; While the epoch is odd, force every reader to the linked/no-fill path,
    ; globally invalidate stale hardware bindings, and publish the new head.
    ldi64 r11, var_dict_index_flags
    ldn r1, r11
    andi r1, 0xFD             ; clear AUTHORITATIVE
    ori r1, 0x04              ; set BUILDING/publication barrier
    str r11, r1
    dclr
    ldi64 r11, var_latest
    str r11, r7

    ; Rebuild newest-first when caller storage is bound.  Saturation is a
    ; successful non-authoritative publication; with no binding, linked lookup
    ; is already the complete stable representation.
    ldi64 r11, var_dict_index_flags
    ldn r1, r11
    andi r1, 0x01
    cmpi r1, 0
    lbrne .latest_store_rebuild
    ldi r1, 0
    ldi64 r11, var_dict_index_flags
    str r11, r1
    lbr .latest_store_done
.latest_store_rebuild:
    ldi r1, 0x05              ; BOUND | BUILDING
    ldi64 r11, var_dict_index_flags
    str r11, r1
    ldi64 r11, dict_index_rebuild
    call.l r11
.latest_store_done:
    ldi64 r11, dict_epoch_end
    call.l r11
    ldi64 r11, dict_index_notify
    call.l r11
    ret.l

; DICT-ROLLBACK ( saved-here saved-latest -- )
; Validate both targets and prove saved-latest is an ancestor before mutating
; any accelerator or dictionary state.  Invalid pairs use the existing
; DICT-FAULT-XT!/ABORT path.  A successful rollback makes the side index
; non-authoritative, globally clears EXT.DICT, publishes HERE/LATEST, then
; rebuilds newest-to-oldest.
w_dict_rollback:
    ldn r7, r14               ; saved-latest
    mov r11, r14
    addi r11, 8
    ldn r9, r11               ; saved-here

    mov r0, r9
    ldi64 r11, dict_target_preflight
    call.l r11
    ; A Bank-0 target must not rewind into BIOS code/static data.  External
    ; targets are naturally above this boot-computed first allocatable byte,
    ; while DICT-BOUNDS! supplies their tighter active-zone lower bound.
    ldi64 r11, var_kernel_data_end
    ldn r0, r11
    cmp r9, r0
    lbrcc dict_fault          ; saved-HERE precedes all allocatable storage
    ldi64 r11, var_here
    ldn r12, r11              ; current-HERE, retained through validation
    cmp r12, r9
    lbrcc dict_fault          ; rollback may not advance HERE

.dict_rollback_ancestry:
    ldi64 r11, var_latest
    ldn r13, r11
    mov r10, r13              ; Floyd hare: links need not follow address order
    ldi r1, 0                 ; saved-latest ancestry proof
.dict_rollback_walk:
    cmp r13, r7
    lbrne .dict_rollback_not_target
    ldi r1, 1
    lbr .dict_rollback_node_ready
.dict_rollback_not_target:
    cmpi r13, 0
    lbreq .dict_rollback_chain_end
    cmpi r1, 0
    lbrne .dict_rollback_node_ready

    ; Before reaching saved-latest, every unlinked header must belong to the
    ; active interval HERE will reclaim.  A mixed Bank0/XMEM history cannot be
    ; represented safely by the two-cell rollback ABI and is rejected.
    cmp r13, r9
    lbrcc dict_fault          ; removed node < saved-HERE
    cmp r13, r12
    lbrcs dict_fault          ; removed node >= current-HERE

.dict_rollback_node_ready:
    cmpi r13, 0
    lbreq .dict_rollback_chain_end
    ldn r13, r13              ; full-chain cursor advances once
    cmpi r10, 0
    lbreq .dict_rollback_walk
    ldn r10, r10              ; cycle detector advances twice
    cmpi r10, 0
    lbreq .dict_rollback_walk
    ldn r10, r10
    cmpi r13, 0
    lbreq .dict_rollback_walk
    cmp r13, r10
    lbreq dict_fault          ; current dictionary chain is cyclic
    lbr .dict_rollback_walk

.dict_rollback_chain_end:
    cmpi r1, 0
    lbreq dict_fault          ; saved head is not an ancestor

    ; The retained suffix may cross Bank 0 and XMEM in either direction, but
    ; no retained header may live in the bytes HERE is about to reclaim.
    ; The preceding full traversal proved this suffix terminates, so no cap or
    ; address-order assumption is needed here.
    mov r13, r7
.dict_rollback_retained:
    cmpi r13, 0
    lbreq .dict_rollback_valid
    cmp r13, r9
    lbrcc .dict_rollback_retained_next ; node < saved-HERE
    cmp r13, r12
    lbrcc dict_fault          ; saved-HERE <= node < current-HERE
.dict_rollback_retained_next:
    ldn r13, r13
    lbr .dict_rollback_retained

.dict_rollback_valid:
    ldi64 r11, dict_epoch_begin
    call.l r11
    addi r14, 16              ; consume the validated pair
    ldi64 r11, var_dict_unlinks
    ldn r1, r11
    inc r1
    str r11, r1               ; a replay under way must not trust its slots

    ; Clear AUTHORITATIVE and raise BUILDING before the global hardware
    ; invalidation or pointer publication.  DCLR is a globally ordered
    ; coherence operation, and lookup uses linked/no-fill mode meanwhile.
    ldi64 r11, var_dict_index_flags
    ldn r1, r11
    andi r1, 0xFD
    ori r1, 0x04
    str r11, r1
    dclr

    ldi64 r11, var_here
    str r11, r9
    ldi64 r11, var_latest
    str r11, r7

    ; With no caller storage bound, the linked dictionary is already the
    ; complete fallback.  Otherwise replace any old SATURATED state with a
    ; fresh BUILDING state and repopulate from the restored head.
    ldi64 r11, var_dict_index_flags
    ldn r1, r11
    andi r1, 0x01
    cmpi r1, 0
    lbrne .dict_rollback_rebuild
    ldi r1, 0
    ldi64 r11, var_dict_index_flags
    str r11, r1               ; unbound stable state after the barrier
    lbr .dict_rollback_done
.dict_rollback_rebuild:
    ldi r1, 0x05              ; BOUND | BUILDING
    ldi64 r11, var_dict_index_flags
    str r11, r1
    ldi64 r11, dict_index_rebuild
    call.l r11
.dict_rollback_done:
    ldi64 r11, dict_epoch_end
    call.l r11
    ret.l

; ALLOT ( n -- )
;   Advances or rewinds HERE only within the active dictionary interval.
;   With external bounds disabled, HERE remains in guarded Bank 0.
w_allot:
    ldn r1, r14               ; R1 = n
    addi r14, 8
    ldi64 r11, var_here
    ldn r0, r11               ; R0 = HERE (current)
    mov r7, r0                ; preserve current HERE for wrap proof
    add r0, r1                ; R0 = HERE + n (target)
    cmpi r1, 0
    lbrmi .allot_negative
    cmp r0, r7
    lbrcc dict_fault           ; non-negative ALLOT wrapped below current HERE
    lbr .allot_target
.allot_negative:
    cmp r7, r0
    lbrcc dict_fault           ; negative ALLOT wrapped above current HERE
.allot_target:
    ldi64 r11, dict_target_preflight
    call.l r11
    ldi64 r11, var_here
    str r11, r0               ; update var_here
    ret.l

; , ( x -- ) store cell at HERE, advance HERE by 8
w_comma:
    ldn r1, r14
    addi r14, 8
    ldi64 r11, var_here
    ldn r0, r11
    ldi r7, 8
    ldi64 r11, dict_preflight
    call.l r11
    str r0, r1
    addi r0, 8
    ldi64 r11, var_here
    str r11, r0
    ret.l

; C, ( c -- ) store byte at HERE, advance 1
w_ccomma:
    ldn r1, r14
    addi r14, 8
    ldi64 r11, var_here
    ldn r0, r11
    ldi r7, 1
    ldi64 r11, dict_preflight
    call.l r11
    st.b r0, r1
    inc r0
    ldi64 r11, var_here
    str r11, r0
    ret.l

; =====================================================================
;  Forth Words — I/O
; =====================================================================

; EMIT ( c -- )
w_emit:
    ldn r1, r14
    addi r14, 8
    sep  r4
    ret.l

; KEY ( -- c )
w_key:
    sep  r5
    subi r14, 8
    str r14, r1
    ret.l

; KEY? ( -- flag )  non-blocking: true if a key is available
w_key_query:
    ldi64 r13, 0xFFFF_FF00_0000_0002   ; UART STATUS register
    ld.b r1, r13
    andi r1, 0x02                       ; bit 1 = RX_AVAIL
    cmpi r1, 0
    ldi r0, 0                           ; assume false
    breq kq_done
    ldi64 r0, 0xFFFFFFFFFFFFFFFF        ; TRUE = -1
kq_done:
    subi r14, 8
    str r14, r0
    ret.l

; CR ( -- )
w_cr:
    ldi64 r11, print_crlf
    call.l r11
    ret.l

; . ( n -- ) print signed + space
w_dot:
    ldn r1, r14
    addi r14, 8
    ldi64 r11, print_number
    call.l r11
    ldi64 r11, print_space
    call.l r11
    ret.l

; U. ( u -- ) print unsigned + space
w_udot:
    ldn r1, r14
    addi r14, 8
    ldi64 r11, print_unsigned
    call.l r11
    ldi64 r11, print_space
    call.l r11
    ret.l

; .S ( -- ) non-destructive stack print
w_dotS:
    ; <depth> items from bottom to top
    ldi r1, 0x3C
    sep  r4
    ; depth
    csrr r1, 0x28                 ; DS_TOP = empty DSP for this context
    sub r1, r14
    lsri r1, 3
    mov r13, r1
    ldi64 r11, print_number
    call.l r11
    ldi64 r10, str_stk_hdr
    ldi64 r11, print_str
    call.l r11
    ; Print bottom → top
    cmpi r13, 0
    breq ds_done
    csrr r0, 0x28
    mov r11, r0                   ; dsp_init = DS_TOP
ds_loop:
    subi r11, 8
    cmp r11, r14
    brcc ds_done
    ldn r1, r11
    ; save R11 on return stack
    subi r15, 8
    str r15, r11
    ldi64 r12, print_number
    call.l r12
    ldi64 r12, print_space
    call.l r12
    ldn r11, r15
    addi r15, 8
    br ds_loop
ds_done:
    ret.l

; HEX ( -- )
w_hex:
    ldi r1, 16
    ldi64 r11, var_base
    str r11, r1
    ret.l

; DECIMAL ( -- )
w_decimal:
    ldi r1, 10
    ldi64 r11, var_base
    str r11, r1
    ret.l

; BASE ( -- addr )
w_base_addr:
    ldi64 r1, var_base
    subi r14, 8
    str r14, r1
    ret.l

; WORDS ( -- )
w_words:
    ldi64 r11, var_latest
    ldn r13, r11
wds_loop:
    cmpi r13, 0
    breq wds_done
    mov r11, r13
    addi r11, 8
    ld.b r12, r11
    andi r12, 0x7F
    inc r11
    ; save R13
    subi r15, 8
    str r15, r13
    mov r9, r11
    ldi64 r11, print_counted
    call.l r11
    ldi64 r11, print_space
    call.l r11
    ldn r13, r15
    addi r15, 8
    ldn r13, r13              ; follow link
    br wds_loop
wds_done:
    ldi64 r11, print_crlf
    call.l r11
    ret.l

; BYE ( -- )
w_bye:
    ldi64 r10, str_bye
    ldi64 r11, print_str
    call.l r11
    ldi64 r11, tx_flush
    call.l r11
    halt

; =====================================================================
;  Forth Words — Memory Dump / Fill
; =====================================================================

; DUMP ( addr n -- )
w_dump:
    ldn r12, r14              ; n
    addi r14, 8
    ldn r9, r14               ; addr
    addi r14, 8
dm_outer:
    cmpi r12, 0
    breq dm_done
    mov r1, r9
    ldi64 r11, print_hex32
    call.l r11
    ldi r1, 0x3A
    sep  r4
    ldi r1, 0x20
    sep  r4
    ldi r13, 16
dm_inner:
    cmpi r12, 0
    breq dm_nl
    cmpi r13, 0
    breq dm_nl
    ld.b r1, r9
    sep  r6
    ldi r1, 0x20
    sep  r4
    inc r9
    dec r12
    dec r13
    br dm_inner
dm_nl:
    ldi64 r11, print_crlf
    call.l r11
    br dm_outer
dm_done:
    ret.l

; FILL ( addr n byte -- )
w_fill:
    ldn r7, r14               ; byte
    addi r14, 8
    ldn r12, r14              ; n → Rn (length for bfill)
    addi r14, 8
    ldn r9, r14               ; addr → Rd
    addi r14, 8
    glo r7                    ; D ← fill byte
    bfill r9, r12             ; EXT.STRING: fill R12 bytes at R9 with D[7:0]
    ret.l

; WFILL ( addr n word -- ) fill n halfwords (16-bit) at addr\n;   Tight inner loop: st.h / addi / dec / cmpi / brne = 4-5 insns per pixel\n;   vs ~10 for the Forth DO W! 2+ LOOP pattern.
w_wfill:
    ldn r7, r14               ; word value
    addi r14, 8
    ldn r12, r14              ; n (word count)
    addi r14, 8
    ldn r9, r14               ; addr
    addi r14, 8
wfl_loop:
    cmpi r12, 0
    breq wfl_done
    st.h r9, r7               ; store halfword
    addi r9, 2                 ; next word address
    dec r12                    ; count--
    br wfl_loop
wfl_done:
    ret.l

; RECT-FILL ( addr stride w h color16 -- )
;   Fill a w×h pixel rectangle at addr with RGB565 color16.
;   addr = pre-computed top-left pixel address.
;   stride = bytes per framebuffer row.
;   Inner loop does st.h per pixel; outer loop advances by stride.
w_rect_fill:
    ldn r1, r14               ; color16
    addi r14, 8
    ldn r13, r14              ; h (row count)
    addi r14, 8
    ldn r11, r14              ; w (pixels per row)
    addi r14, 8
    ldn r0, r14               ; stride (bytes per row)
    addi r14, 8
    ldn r9, r14               ; addr (top-left pixel)
    addi r14, 8
.rf_row:
    cmpi r13, 0
    breq .rf_done
    mov r7, r9                 ; row pointer
    mov r12, r11               ; column counter = w
.rf_col:
    cmpi r12, 0
    breq .rf_next
    st.h r7, r1                ; write pixel
    addi r7, 2
    dec r12
    br .rf_col
.rf_next:
    add r9, r0                 ; addr += stride
    dec r13
    br .rf_row
.rf_done:
    ret.l

; BLIT-GLYPH ( glyph-addr pixel-addr stride fg16 -- )
;   Render an 8×8 bitmap glyph to the framebuffer.
;   Only foreground (set) bits are written; background is transparent.
;   glyph-addr = address of 8 bytes of font bitmap (MSB = leftmost).
;   pixel-addr = pre-computed top-left pixel address.
;   stride = bytes per framebuffer row.
;   fg16 = RGB565 foreground color.
w_blit_glyph:
    ; Save R2 (ram_size — must be preserved)
    subi r15, 8
    str r15, r2
    ldn r1, r14               ; fg16
    addi r14, 8
    ldn r0, r14               ; stride
    addi r14, 8
    ldn r9, r14               ; pixel-addr
    addi r14, 8
    ldn r11, r14              ; glyph-addr
    addi r14, 8
    cmpi r11, 0
    breq .bg_ret
    ldi r13, 8                 ; row counter
.bg_row:
    cmpi r13, 0
    breq .bg_ret
    ld.b r7, r11               ; load font row byte
    inc r11                    ; next font byte
    mov r12, r9                ; pixel pointer for this row
    ldi r10, 8                 ; column counter
.bg_col:
    cmpi r10, 0
    breq .bg_next
    mov r2, r7                 ; copy row byte to temp
    andi r2, 0x80              ; test MSB
    breq .bg_skip
    st.h r12, r1               ; write fg pixel
.bg_skip:
    lsli r7, 1                 ; shift row byte left
    addi r12, 2                ; next pixel column
    dec r10
    br .bg_col
.bg_next:
    add r9, r0                 ; pixel-addr += stride
    dec r13
    br .bg_row
.bg_ret:
    ; Restore R2
    ldn r2, r15
    addi r15, 8
.bg_done:
    ret.l

; BLIT-STRING ( c-addr len pixel-addr stride fg16 font-base -- )
;   Render a string of 8×8 glyphs to the framebuffer.
;   Foreground-only (transparent background). Chars < 0x20 clamped
;   to space (0x20). Each glyph advances pixel-addr by 16 (8 pixels
;   × 2 bytes per RGB565 pixel).
;
;   Register allocation:
;     R0 = stride
;     R1 = fg16
;     R7 = font row byte / bit-test temp
;     R9 = pixel-addr (current glyph origin)
;     R10 = column counter (inner)
;     R11 = glyph-addr (current char's font data)
;     R12 = pixel pointer (inner row)
;     R13 = row counter (inner)
;     Uses R2 as andi bit-test temp — saved/restored on RSP.
;     Outer-loop state (pixel-addr, len, c-addr, font-base) held on RSP.
w_blit_string:
    ; Save R2 (ram_size — must be preserved)
    subi r15, 8
    str r15, r2
    ldn r11, r14              ; font-base
    addi r14, 8
    ldn r1, r14               ; fg16
    addi r14, 8
    ldn r0, r14               ; stride
    addi r14, 8
    ldn r9, r14               ; pixel-addr
    addi r14, 8
    ldn r13, r14              ; len
    addi r14, 8
    ldn r7, r14               ; c-addr
    addi r14, 8
    ; Early-out: len==0
    cmpi r13, 0
    lbreq .bstr_ret
    ; Push outer-loop state onto RSP: font-base, c-addr, len, pixel-addr
    subi r15, 8
    str r15, r11              ; font-base
    subi r15, 8
    str r15, r7               ; c-addr
    subi r15, 8
    str r15, r13              ; len
    subi r15, 8
    str r15, r9               ; pixel-addr
.bstr_char:
    ; Reload outer state from RSP
    ldn r9, r15               ; pixel-addr
    ld.d r13, r15, 1          ; len          (R15 + 1×8)
    cmpi r13, 0
    lbreq .bstr_pop
    ld.d r7, r15, 2           ; c-addr       (R15 + 2×8)
    ld.d r11, r15, 3          ; font-base    (R15 + 3×8)
    ; Load character byte
    ld.b r10, r7              ; char = *c-addr
    inc r7                    ; c-addr++
    ; Save updated c-addr to RSP frame [R15+16]
    mov r2, r15
    addi r2, 16
    str r2, r7
    ; Clamp char < 0x20 to space
    cmpi r10, 0x20
    brcs .bstr_noclamp        ; carry set = r10 >= 0x20, skip clamp
    ldi r10, 0x20
.bstr_noclamp:
    ; glyph-addr = font-base + (char - 0x20) * 8
    subi r10, 0x20
    lsli r10, 3               ; * 8
    add r11, r10              ; r11 = font_base + offset
    ; Blit 8×8 glyph (same as w_blit_glyph inner loop)
    ldi r13, 8                ; row counter
.bstr_grow:
    cmpi r13, 0
    breq .bstr_gnext
    ld.b r7, r11              ; load font row byte
    inc r11
    mov r12, r9               ; pixel pointer for this row
    ldi r10, 8                ; column counter
.bstr_gcol:
    cmpi r10, 0
    breq .bstr_grnext
    mov r2, r7                ; copy to temp
    andi r2, 0x80             ; test MSB
    breq .bstr_gskip
    st.h r12, r1              ; write fg pixel
.bstr_gskip:
    lsli r7, 1
    addi r12, 2
    dec r10
    br .bstr_gcol
.bstr_grnext:
    add r9, r0                ; pixel-addr += stride
    dec r13
    br .bstr_grow
.bstr_gnext:
    ; Advance pixel-addr: reload original row origin, add 16
    ldn r9, r15               ; pixel-addr (row 0 of this glyph)
    addi r9, 16               ; next glyph column (8 pixels × 2 bytes)
    str r15, r9               ; save updated pixel-addr
    ; Decrement len
    ld.d r13, r15, 1          ; len          (R15 + 1×8)
    dec r13
    ; Save updated len to RSP frame [R15+8]
    mov r2, r15
    addi r2, 8
    str r2, r13               ; save updated len
    br .bstr_char
.bstr_pop:
    ; Pop RSP frame (4 cells)
    addi r15, 32
.bstr_ret:
    ; Restore R2
    ldn r2, r15
    addi r15, 8
    ret.l

; VRAM-COPY ( src dst stride w h -- )
;   Copy a w×h byte rectangle within VRAM.
;   Handles overlapping regions: if dst > src, copies bottom-to-top
;   (scroll-safe).  w is width in bytes, h is height in rows.
;
;   Register allocation:
;     R0 = src row pointer
;     R1 = dst row pointer
;     R7 = stride
;     R9 = width (saved for reload each row)
;     R10 = height (row counter, counted down)
;     R11 = byte counter for inner loop
;     R12 = temp data (byte being copied)
;     R13 = inner copy pointer (src)
;     Uses R2 temporarily — saved/restored on RSP.
w_vram_copy:
    ; Save R2 (ram_size — must be preserved)
    subi r15, 8
    str r15, r2
    ldn r10, r14              ; h
    addi r14, 8
    ldn r9, r14               ; w (bytes)
    addi r14, 8
    ldn r7, r14               ; stride
    addi r14, 8
    ldn r1, r14               ; dst
    addi r14, 8
    ldn r0, r14               ; src
    addi r14, 8
    ; Early-out: h==0 or w==0
    cmpi r10, 0
    lbreq .vc_ret
    cmpi r9, 0
    lbreq .vc_ret
    ; Overlap check: if dst > src, copy bottom-to-top
    cmp r1, r0
    lbrcs .vc_forward         ; dst < src → forward safe
    lbreq .vc_ret             ; dst == src → no-op
    ; Backward: advance src and dst to last row
    ;   offset = (h - 1) * stride
    mov r2, r10
    dec r2
    mul r2, r2, r7            ; r2 = (h-1) * stride
    add r0, r2                ; src += offset
    add r1, r2                ; dst += offset
.vc_backward:
    cmpi r10, 0
    lbreq .vc_ret
    mov r13, r0               ; src row ptr
    mov r12, r1               ; dst row ptr (reuse r12 temporarily)
    mov r11, r9               ; byte counter = w
.vc_brow:
    cmpi r11, 0
    breq .vc_bnext
    ld.b r2, r13              ; read byte from src
    st.b r12, r2              ; write byte to dst
    inc r13
    inc r12
    dec r11
    br .vc_brow
.vc_bnext:
    sub r0, r7                ; src -= stride (move up one row)
    sub r1, r7                ; dst -= stride
    dec r10
    br .vc_backward
.vc_forward:
    cmpi r10, 0
    lbreq .vc_ret
    mov r13, r0               ; src row ptr
    mov r12, r1               ; dst row ptr
    mov r11, r9               ; byte counter = w
.vc_frow:
    cmpi r11, 0
    breq .vc_fnext
    ld.b r2, r13              ; read byte
    st.b r12, r2              ; write byte
    inc r13
    inc r12
    dec r11
    br .vc_frow
.vc_fnext:
    add r0, r7                ; src += stride
    add r1, r7                ; dst += stride
    dec r10
    br .vc_forward
.vc_ret:
    ; Restore R2
    ldn r2, r15
    addi r15, 8
    ret.l

; =====================================================================
;  Forth Words — Tile Engine
; =====================================================================

; TI ( -- ) print tile CSR info
w_ti:
    ldi64 r10, str_ti_mode
    ldi64 r11, print_str
    call.l r11
    csrr r1, 0x14
    sep  r6
    ldi64 r10, str_ti_ctrl
    ldi64 r11, print_str
    call.l r11
    csrr r1, 0x15
    sep  r6
    ldi64 r11, print_crlf
    call.l r11
    ldi64 r10, str_ti_src0
    ldi64 r11, print_str
    call.l r11
    csrr r1, 0x16
    ldi64 r11, print_hex32
    call.l r11
    ldi64 r10, str_ti_src1
    ldi64 r11, print_str
    call.l r11
    csrr r1, 0x17
    ldi64 r11, print_hex32
    call.l r11
    ldi64 r10, str_ti_dst
    ldi64 r11, print_str
    call.l r11
    csrr r1, 0x18
    ldi64 r11, print_hex32
    call.l r11
    ldi64 r11, print_crlf
    call.l r11
    ldi64 r10, str_ti_acc
    ldi64 r11, print_str
    call.l r11
    csrr r1, 0x19
    ldi64 r11, print_hex32
    call.l r11
    ldi r1, 0x20
    sep  r4
    csrr r1, 0x1A
    ldi64 r11, print_hex32
    call.l r11
    ldi r1, 0x20
    sep  r4
    csrr r1, 0x1B
    ldi64 r11, print_hex32
    call.l r11
    ldi r1, 0x20
    sep  r4
    csrr r1, 0x1C
    ldi64 r11, print_hex32
    call.l r11
    ldi64 r11, print_crlf
    call.l r11
    ret.l

; TVIEW ( addr -- ) display 64 bytes as 4×16 hex grid
w_tview:
    ldn r9, r14
    addi r14, 8
    ldi r13, 4
tv_o:
    ldi r12, 16
tv_i:
    ld.b r1, r9
    sep  r6
    ldi r1, 0x20
    sep  r4
    inc r9
    dec r12
    cmpi r12, 0
    brne tv_i
    ldi64 r11, print_crlf
    call.l r11
    dec r13
    cmpi r13, 0
    brne tv_o
    ret.l

; TFILL ( addr byte -- ) fill 64 bytes
w_tfill:
    ldn r7, r14
    addi r14, 8
    ldn r9, r14
    addi r14, 8
    ldi r12, 64
    glo r7                    ; D ← fill byte
    bfill r9, r12             ; EXT.STRING: fill 64 bytes at R9 with D[7:0]
    ret.l

; TSRC0! ( addr -- )
w_tsrc0:
    ldn r0, r14
    addi r14, 8
    csrw 0x16, r0
    ret.l

; TSRC1! ( addr -- )
w_tsrc1:
    ldn r0, r14
    addi r14, 8
    csrw 0x17, r0
    ret.l

; TDST! ( addr -- )
w_tdst:
    ldn r0, r14
    addi r14, 8
    csrw 0x18, r0
    ret.l

; TMODE! ( n -- )
w_tmode:
    ldn r0, r14
    addi r14, 8
    csrw 0x14, r0
    ret.l

; TCTRL! ( n -- )
w_tctrl:
    ldn r0, r14
    addi r14, 8
    csrw 0x15, r0
    ret.l

; Tile operations (no stack args)
w_tadd:
    t.add
    ret.l
w_tsub:
    t.sub
    ret.l
w_tand:
    t.and
    ret.l
w_tor:
    t.or
    ret.l
w_txor:
    t.xor
    ret.l
w_tmul:
    t.mul
    ret.l
w_tdot:
    t.dot
    ret.l
w_tsum:
    t.sum
    ret.l
w_tmin:
    t.rmin
    ret.l
w_tmax:
    t.rmax
    ret.l
w_ttrans:
    t.trans
    ret.l
w_tzero:
    t.zero
    ret.l

; CYCLES ( -- n )
w_cycles:
    ldi64 r11, 0xFFFF_FF00_0000_0100
    ld.w r1, r11
    subi r14, 8
    str r14, r1
    ret.l

; ACC@ ( -- n ) read ACC0 to stack
w_acc_fetch:
    csrr r0, 0x19
    subi r14, 8
    str r14, r0
    ret.l

; ACC1@ ( -- n ) read ACC1 to stack
w_acc1_fetch:
    csrr r0, 0x1A
    subi r14, 8
    str r14, r0
    ret.l

; ACC2@ ( -- n ) read ACC2 to stack
w_acc2_fetch:
    csrr r0, 0x1B
    subi r14, 8
    str r14, r0
    ret.l

; ACC3@ ( -- n ) read ACC3 to stack
w_acc3_fetch:
    csrr r0, 0x1C
    subi r14, 8
    str r14, r0
    ret.l

; TPOPCNT ( -- ) popcount reduction, result in ACC
w_tpopcnt:
    t.popcnt
    ret.l

; TL1 ( -- ) L1 norm reduction, result in ACC
w_tl1:
    t.l1
    ret.l

; TEMIN ( -- ) element-wise min, writes to DST tile
w_temin:
    t.min
    ret.l

; TEMAX ( -- ) element-wise max, writes to DST tile
w_temax:
    t.max
    ret.l

; TABS ( -- ) element-wise absolute value, writes to DST tile
w_tabs:
    t.abs
    ret.l

; TSUMSQ ( -- ) sum-of-squares reduction, result in ACC
w_tsumsq:
    t.sumsq
    ret.l

; TMINIDX ( -- ) argmin reduction, index in ACC0, value in ACC1
w_tminidx:
    t.minidx
    ret.l

; TMAXIDX ( -- ) argmax reduction, index in ACC0, value in ACC1
w_tmaxidx:
    t.maxidx
    ret.l

; TWMUL ( -- ) widening multiply, output to TDST and TDST+64
w_twmul:
    t.wmul
    ret.l

; TMAC ( -- ) multiply-accumulate in-place: dst[i] += a[i]*b[i]
w_tmac:
    t.mac
    ret.l

; TFMA ( -- ) fused multiply-add: dst[i] = a[i]*b[i] + dst[i]
w_tfma:
    t.fma
    ret.l

; TDOTACC ( -- ) 4-way chunked dot product into ACC0-ACC3
w_tdotacc:
    t.dotacc
    ret.l

; TAMAC ( -- ) full-width lane-wise accumulate into the owned TACC
w_tamac:
    t.amac
    ret.l

; TACC lifecycle operations (no stack args).  Addressed operations use the
; caller's existing TSRC0/TDST CSR shadows, just like the underlying ISA.
w_tacc_try:
    t.acc.try
    ret.l
w_tacc_clear:
    t.acc.clear
    ret.l
w_tacc_load:
    t.acc.load
    ret.l
w_tacc_store:
    t.acc.store
    ret.l
w_tacc_release:
    t.acc.release
    ret.l

; TACC-STATUS@ ( -- u ) raw caller-relative TACC_STATUS value
w_tacc_status_fetch:
    csrr r0, 0x1D
    subi r14, 8
    str r14, r0
    ret.l

; TACC-CLAIM? ( -- flag ) make one nonblocking claim attempt and return MINE.
; This deliberately contains no PAUSE, retry loop, or hidden scheduler policy.
w_tacc_claim_q:
    t.acc.try
    csrr r0, 0x1D
    andi r0, 0x02
    cmpi r0, 0
    breq .tacc_claim_no
    ldi64 r0, 0xFFFF_FFFF_FFFF_FFFF
    br .tacc_claim_push
.tacc_claim_no:
    ldi r0, 0
.tacc_claim_push:
    subi r14, 8
    str r14, r0
    ret.l

; TAMAC-SCALAR ( x -- ) TAMAC's broadcast form (E5 06 Rn): each lane of the
; tile at TSRC0 times the low lane-width bits of x, accumulated into the
; owned TACC.  x is consumed before the instruction runs.
w_tamac_scalar:
    ldn r7, r14
    addi r14, 8
    t.amac r7
    ret.l

; TAMAC-SCALARS ( tiles xs n -- ) TAMAC's broadcast form over n consecutive
; 64-byte tiles from tiles: tile i times scalar i of the vector at xs, whose
; scalars are packed little-endian at the lane width of TMODE's format.
; Each step sets TSRC0 to its tile, reads its scalar, then accumulates, so
; TSRC0 is left at the last tile reached and a fault stops the run there.
; The hosted simulator runs the same steps (simulator/accel/tacc_service.h).
w_tamac_scalars:
    ldn r12, r14              ; n
    mov r11, r14
    addi r11, 8
    ldn r9, r11               ; xs
    addi r11, 8
    ldn r13, r11              ; tiles
    addi r14, 24
    cmpi r12, 0
    breq .tamac_scalars_done
    csrr r0, 0x14             ; TMODE
    andi r0, 0x0F             ; its element width
    ldi64 r11, tamac_scalar_widths
    add r11, r0
    ld.b r11, r11             ; one scalar's bytes
.tamac_scalars_loop:
    mov r0, r13
    csrw 0x16, r0             ; TSRC0 = this tile
    cmpi r11, 1
    brne .tamac_scalars_half
    ld.b r7, r9
    br .tamac_scalars_accumulate
.tamac_scalars_half:
    cmpi r11, 2
    brne .tamac_scalars_word
    ld.h r7, r9
    br .tamac_scalars_accumulate
.tamac_scalars_word:
    cmpi r11, 4
    brne .tamac_scalars_cell
    ld.w r7, r9
    br .tamac_scalars_accumulate
.tamac_scalars_cell:
    ldn r7, r9
.tamac_scalars_accumulate:
    t.amac r7
    addi r13, 64
    add r9, r11
    dec r12
    cmpi r12, 0
    brne .tamac_scalars_loop
.tamac_scalars_done:
    ret.l

; One TAMAC-SCALARS scalar's bytes for each TMODE element width: the lane
; width of each defined format, and one byte for a reserved code, whose
; TAMAC traps once that byte is read.
tamac_scalar_widths:
    .db 1, 2, 4, 8, 2, 2, 4, 8, 1, 1, 1, 1, 1, 1, 1, 1

; TACC-SEND and TACC-RELAY are the checked image words: they return a
; status for every failure and never trap.  Each failure has its own:
;   0 OK          the image arrived
;   1 NOT-OWNER   the caller does not own TACC
;   2 INVALID     TACC holds no image (TACC-SEND)
;   3 FORMAT      TMODE names no TACC format (TACC-RELAY)
;   4 MISALIGNED  an image address is not 64-byte aligned
;   5 NO-ROUTE    an image has no route: it leaves the memory region it
;                 starts in, starts in none, or, for a source, lies in a
;                 chiplet port's window, or, for a destination, runs past
;                 its port's window
;   6 REFUSED     a chiplet port's window did not take the store: the port
;                 does not admit MegaPad's writes, or the chiplet refused,
;                 failed or left the write unanswered
;   7 TRANSPORT   external memory failed or left a word unanswered
; Every check runs before the first instruction, so statuses 1 to 5 change
; nothing.  The instructions' bus faults come back through the bus-fault
; handler, which recognizes the three sites below and resumes each with
; R0 = 1.  The hosted simulator returns the same statuses
; (simulator/accel/tacc_service.h); having no external-memory transport, it
; never returns 7.

; _tacc_span_inside: R0 = 1 when the 256 bytes at R1 lie wholly inside the
; region of base R0 and size R7, else 0.  Clobbers R7 and R11.
_tacc_span_inside:
    ldi64 r11, 256
    cmp r7, r11
    brcc .tacc_inside_no          ; the region is smaller than an image
    sub r7, r11                   ; the last offset at which one fits
    cmp r1, r0
    brcc .tacc_inside_no          ; the image starts below the region
    mov r11, r1
    sub r11, r0                   ; its offset in the region
    cmp r11, r7
    brgt .tacc_inside_no
    ldi r0, 1
    ret.l
.tacc_inside_no:
    ldi r0, 0
    ret.l

; _tacc_image_route: where the TACC memory port takes the 256-byte image at
; the 64-byte-aligned address R1.  R0 = 0 when it lies wholly inside one
; memory region System Info reports (Bank 0, HBW, external memory or VRAM),
; 1 when R12 is nonzero and it lies wholly inside one built chiplet port's
; window (docs/chiplet-link.md, section 3), and 5 (NO-ROUTE) otherwise.
; These are the port's own routing rules: no region or window meets the
; device window, so a span that reaches it routes nowhere.  Preserves R1,
; R9, R12 and R13; clobbers R7, R10 and R11.
_tacc_image_route:
    ldi r0, 0                           ; Bank 0 starts at zero
    ldi64 r11, 0xFFFF_FF00_0000_0308    ; BANK0_SIZE
    ldn r7, r11
    ldi64 r11, _tacc_span_inside
    call.l r11
    cmpi r0, 0
    lbrne .tacc_route_memory
    ldi64 r11, 0xFFFF_FF00_0000_0320    ; HBW_BASE, then HBW_SIZE
    ldn r0, r11
    addi r11, 8
    ldn r7, r11
    ldi64 r11, _tacc_span_inside
    call.l r11
    cmpi r0, 0
    lbrne .tacc_route_memory
    ldi64 r11, 0xFFFF_FF00_0000_0338    ; EXT_MEM_BASE, then EXT_MEM_SIZE
    ldn r0, r11
    addi r11, 8
    ldn r7, r11
    ldi64 r11, _tacc_span_inside
    call.l r11
    cmpi r0, 0
    lbrne .tacc_route_memory
    ldi64 r11, 0xFFFF_FF00_0000_0350    ; VRAM_BASE, then VRAM_SIZE
    ldn r0, r11
    addi r11, 8
    ldn r7, r11
    ldi64 r11, _tacc_span_inside
    call.l r11
    cmpi r0, 0
    lbrne .tacc_route_memory
    ; A store image may lie in a port's window: port p's is the 2^W bytes
    ; at 0x0100_0000_0000_0000 + p * 2^W, CHIPLET_PORTS giving W and the
    ; ports built.
    cmpi r12, 0
    lbreq .tacc_route_none
    ldi64 r11, 0xFFFF_FF00_0000_0370    ; CHIPLET_PORTS
    ldn r7, r11
    mov r0, r7
    lsri r0, 8
    lsri r0, 8
    lsri r0, 8
    andi r0, 0xFF                       ; W
    andi r7, 0xFF                       ; the ports built
    ldi64 r10, 0x0100_0000_0000_0000
    cmp r1, r10
    lbrcc .tacc_route_none              ; below the first window
    mov r11, r1
    sub r11, r10                        ; the offset from the first window
    mov r10, r11
    shr r10, r0                         ; the port whose window that is
    cmp r10, r7
    lbrcs .tacc_route_none              ; beyond the ports built
    ldi r7, 1
    shl r7, r0
    subi r7, 1                          ; a window's last offset
    and r11, r7                         ; the offset inside the window
    sub r7, r11
    ldi r10, 255
    cmp r7, r10
    lbrcc .tacc_route_none              ; the image runs past the window
    ldi r0, 1
    ret.l
.tacc_route_memory:
    ldi r0, 0
    ret.l
.tacc_route_none:
    ldi r0, 5
    ret.l

; TACC-SEND ( dst -- status ) stores what the owned TACC holds to dst, in
; memory or a chiplet port's window, as TACC-STORE stores it: the canonical
; image of its format.  Checks run in this order: 1 NOT-OWNER, 2 INVALID,
; 4 MISALIGNED, 5 NO-ROUTE.  A store that faults gives 6 REFUSED for a
; window and 7 TRANSPORT for memory, with TACC as it was.  TDST holds dst
; once the store runs.
w_tacc_send:
    ldn r13, r14              ; dst, whose cell takes the status
    csrr r0, 0x1D             ; TACC_STATUS
    mov r7, r0
    andi r0, 0x02             ; MINE
    cmpi r0, 0
    lbreq .tacc_send_not_owner
    andi r7, 0x04             ; VALID
    cmpi r7, 0
    lbreq .tacc_send_invalid
    mov r0, r13
    andi r0, 0x3F
    cmpi r0, 0
    lbrne .tacc_send_misaligned
    mov r1, r13
    ldi r12, 1                ; a window may hold a store image
    ldi64 r11, _tacc_image_route
    call.l r11
    cmpi r0, 5
    lbreq .tacc_send_publish
    mov r12, r0               ; 1 when the image goes to a window
    mov r0, r13
    csrw 0x18, r0             ; TDST
    ; The zero status is in place before the store, so its completion
    ; falls through the label the bus-fault handler resumes at.
    ldi r0, 0
    t.acc.store
.tacc_send_store_return:
    cmpi r0, 0
    lbreq .tacc_send_publish
    ldi r0, 7                 ; TRANSPORT
    cmpi r12, 0
    lbreq .tacc_send_publish
    ldi r0, 6                 ; REFUSED
    lbr .tacc_send_publish
.tacc_send_not_owner:
    ldi r0, 1
    lbr .tacc_send_publish
.tacc_send_invalid:
    ldi r0, 2
    lbr .tacc_send_publish
.tacc_send_misaligned:
    ldi r0, 4
.tacc_send_publish:
    str r14, r0
    ret.l

; TACC-RELAY ( src dst -- status ) moves the 256-byte image at src into dst
; through the owned TACC: TACC-LOAD from src in TMODE's format, then
; TACC-STORE to dst, in memory or a chiplet port's window.  Checks run
; before the load, in this order: 1 NOT-OWNER, 3 FORMAT, 4 MISALIGNED
; (either address), 5 NO-ROUTE (src, then dst; src may not be a window).
; Once the load runs, TSRC0 and TDST hold src and dst.  A load that faults
; gives 7 TRANSPORT with TACC as it was; a store that faults gives 6
; REFUSED for a window and 7 TRANSPORT for memory, with TACC holding the
; loaded image, valid and clean.
w_tacc_relay:
    ldn r13, r14              ; dst
    addi r14, 8
    ldn r9, r14               ; src, whose cell takes the status
    csrr r0, 0x1D             ; TACC_STATUS
    andi r0, 0x02             ; MINE
    cmpi r0, 0
    lbreq .tacc_relay_not_owner
    csrr r0, 0x14             ; TMODE
    andi r0, 0x0F             ; its element width
    cmpi r0, 3
    lbreq .tacc_relay_format  ; U64
    cmpi r0, 8
    lbrcs .tacc_relay_format  ; a reserved code
    mov r0, r9
    or r0, r13
    andi r0, 0x3F
    cmpi r0, 0
    lbrne .tacc_relay_misaligned
    mov r1, r9
    ldi r12, 0                ; a load image may not lie in a window
    ldi64 r11, _tacc_image_route
    call.l r11
    cmpi r0, 0
    lbrne .tacc_relay_publish ; 5 NO-ROUTE
    mov r1, r13
    ldi r12, 1
    ldi64 r11, _tacc_image_route
    call.l r11
    cmpi r0, 5
    lbreq .tacc_relay_publish
    mov r12, r0               ; 1 when the image goes to a window
    mov r0, r9
    csrw 0x16, r0             ; TSRC0
    mov r0, r13
    csrw 0x18, r0             ; TDST
    ldi r0, 0
    t.acc.load
.tacc_relay_load_return:
    cmpi r0, 0
    lbreq .tacc_relay_store
    ldi r0, 7                 ; TRANSPORT
    lbr .tacc_relay_publish
.tacc_relay_store:
    t.acc.store               ; R0 is still zero
.tacc_relay_store_return:
    cmpi r0, 0
    lbreq .tacc_relay_publish
    ldi r0, 7                 ; TRANSPORT
    cmpi r12, 0
    lbreq .tacc_relay_publish
    ldi r0, 6                 ; REFUSED
    lbr .tacc_relay_publish
.tacc_relay_not_owner:
    ldi r0, 1
    lbr .tacc_relay_publish
.tacc_relay_format:
    ldi r0, 3
    lbr .tacc_relay_publish
.tacc_relay_misaligned:
    ldi r0, 4
.tacc_relay_publish:
    str r14, r0
    ret.l

; TMODE@ ( -- n ) read current tile mode
w_tmode_fetch:
    csrr r0, 0x14
    subi r14, 8
    str r14, r0
    ret.l

; TVSEL ( -- ) [TDST] lane <- msb([TDST]) ? [TSRC0] : [TSRC1]
; (docs/floating-point.md §6.4).
w_tvsel:
    t.vsel
    ret.l

; TCVT ( ew -- ) convert the tile region from TMODE.EW to format ew
; (docs/floating-point.md §6.3).  The target is part of the instruction, so
; each code has its own table entry; codes above 15 use reserved code 15,
; which traps exactly as the instruction does.
w_tcvt:
    ldn r0, r14
    addi r14, 8
    cmpi r0, 16
    brcc .tcvt_dispatch
    ldi r0, 15
.tcvt_dispatch:
    lsli r0, 2
    ldi64 r11, w_tcvt_table
    add r11, r0
    call.l r11
    ret.l
w_tcvt_table:
    t.cvt 0
    ret.l
    t.cvt 1
    ret.l
    t.cvt 2
    ret.l
    t.cvt 3
    ret.l
    t.cvt 4
    ret.l
    t.cvt 5
    ret.l
    t.cvt 6
    ret.l
    t.cvt 7
    ret.l
    t.cvt 8
    ret.l
    t.cvt 9
    ret.l
    t.cvt 10
    ret.l
    t.cvt 11
    ret.l
    t.cvt 12
    ret.l
    t.cvt 13
    ret.l
    t.cvt 14
    ret.l
    t.cvt 15
    ret.l

; TCMP ( pred -- ) [TDST] lane <- all ones when pred([TSRC0], [TSRC1]),
; else zero (docs/floating-point.md §6.5).  Predicates above 7 use an entry
; with function bits [7:6] set, which traps exactly as the instruction does.
w_tcmp:
    ldn r0, r14
    addi r14, 8
    cmpi r0, 8
    brcc .tcmp_dispatch
    ldi r0, 8
.tcmp_dispatch:
    lsli r0, 2
    ldi64 r11, w_tcmp_table
    add r11, r0
    call.l r11
    ret.l
w_tcmp_table:
    t.cmp eq
    ret.l
    t.cmp ne
    ret.l
    t.cmp lt
    ret.l
    t.cmp le
    ret.l
    t.cmp gt
    ret.l
    t.cmp ge
    ret.l
    t.cmp unord
    ret.l
    t.cmp ord
    ret.l
    .db 0xF8, 0xE0, 0xC7
    ret.l

; TCTRL@ ( -- n ) read current tile ctrl
w_tctrl_fetch:
    csrr r0, 0x15
    subi r14, 8
    str r14, r0
    ret.l

; EXECUTE ( xt -- ) call execution token
w_execute:
    ldn r9, r14
    addi r14, 8
    call.l r9
    ret.l

; ' ( "name" -- xt ) find word, push code field address
w_tick:
    ldi64 r11, parse_word
    call.l r11
    cmpi r12, 0
    breq tick_no_name
    ldi64 r11, find_word
    call.l r11
    cmpi r9, 0
    breq tick_refuse
    ldi64 r11, entry_to_code
    call.l r11
    subi r14, 8
    str r14, r9
    ret.l

; ' and ['] refuse a name the dictionary does not hold, and a missing name,
; as the simulator does: nothing goes on with a token that does not exist,
; so IS of a misspelt name writes nothing and a misspelt ['] stops the
; definition.  The message is an undefined word's, "NAME ? (not found)".
; The error then takes the fault path with -13, the standard code for an
; undefined word.  The FAULT-XT! callback runs first; KDOS's THROWs the code
; to the innermost CATCH, where a checked EVALUATE reports it and its caller
; rolls the source back.  With no callback, or when it returns, the machine
; recovers as from a fault: interpret state, no definition pending, clean
; stacks and the prompt.
tick_no_name:
    ldi64 r11, var_word_len
    str r11, r12              ; R12 = 0: the message names nothing
tick_refuse:
    ldi64 r11, var_word_addr
    ldn r9, r11
    ldi64 r11, var_word_len
    ldn r12, r11
    ldi64 r11, print_counted
    call.l r11
    ldi64 r10, str_undefined
    ldi64 r11, print_str
    call.l r11
    ldi64 r11, var_fault_xt
    ldn r11, r11
    cmpi r11, 0
    breq tick_refuse_recover
    ldi64 r1, 0xFFFFFFFFFFFFFFF3      ; -13 undefined word
    subi r14, 8
    str r14, r1
    call.l r11
tick_refuse_recover:
    ldi64 r11, fault_recover
    call.l r11                ; never returns

; ['] ( "name" -- ) IMMEDIATE — compile-time: parse word, compile its XT as literal
;   Equivalent to: ' name LITERAL
w_bracket_tick:
    ldi64 r11, w_tick         ; reuse ' to parse and look up
    call.l r11
    ldn r1, r14               ; pop XT from stack
    addi r14, 8
    ldi64 r11, compile_literal ; compile it as a literal into current definition
    call.l r11
    ; --- reloc tracking: record the XT literal's 8-byte immediate ---
    mov r1, r0
    subi r1, 13               ; R0 = new HERE; immediate at HERE-13
    ldi64 r11, reloc_record
    call.l r11
    ret.l

; >BODY ( xt -- addr ) data-field address of a CREATEd word
;   CREATE's trampoline is 30 bytes, so data field = xt + 30.
w_to_body:
    ldn r0, r14
    addi r0, 30
    str r14, r0
    ret.l

; =====================================================================
;  Compilation Helpers
; =====================================================================

; =====================================================================
;  Phase 3 — SEP NEXT/EXIT Dispatch Handlers (R16, R17)
; =====================================================================
;  R16 = NEXT: dispatch a JIT-compiled call via inline XT
;  R17 = EXIT: return from a word via RSP pop, for code compiled before
;        returns became RET.L (images built earlier still use it)
;
;  Compiled call site (10 bytes):   sep r16 (F4 A0) + 8-byte LE XT
;  Compiled return (1 byte):        ret.l (0E)
;
;  When sep r16 executes, R3 freezes at the byte after the 2-byte
;  instruction — i.e. the first byte of the inline 8-byte XT.
;  NEXT reads the XT, advances R3 past it (return address), pushes
;  R3 onto RSP, then dispatches to the target via sep r3.
;
;  A compiled word returns with RET.L, which pops RSP into the program
;  counter in one 2-cycle instruction.  sep r17 did the same through EXIT
;  (pop RSP into R3, sep r3) and its trampoline in 7 cycles.
;
;  Both handlers end with a `br` trampoline so subsequent sep r16/r17
;  invocations re-enter correctly (R16/R17 freeze at the br).
; =====================================================================

forth_next:                           ; R16 is PC here
    ldn  r11, r3                      ; fetch 8-byte XT from R3
    addi r3, 8                        ; advance R3 past the inline XT
    subi r15, 8
    str  r15, r3                      ; push return address onto RSP
    mov  r3, r11                      ; R3 ← target word code
    sep  r3                           ; dispatch to target
    br   forth_next                   ; re-entry trampoline

forth_exit:                           ; R17 is PC here
    ldn  r3, r15                      ; pop return address from RSP
    addi r15, 8
    sep  r3                           ; resume caller
    br   forth_exit                   ; re-entry trampoline

; compile_call: emit "sep r16; <XT>" at HERE  (Phase 3 hybrid STC).
;   R1 = target address.  Advances HERE by 10 bytes.
;   sep r16       = 0xF4 0xA0                      = 2 bytes (REX + SEP)
;   <8 bytes LE>  = inline XT                       = 8 bytes
compile_call:
    ldi64 r11, var_here
    ldn r0, r11               ; R0 = HERE
    ldi r7, 10
    ldi64 r11, dict_preflight
    call.l r11
    sex r0                    ; R(X) = HERE for STXI chain
    ; REX prefix for R16: 0xF4
    ldi r7, 0xF4
    glo r7
    stxi
    ; SEP opcode, lower nibble 0 (R16 & 0xF): 0xA0
    ldi r7, 0xA0
    glo r7
    stxi
    ; 8 bytes of target address (little-endian) via GLO/GHI
    glo  r1                   ; D ← R1[7:0]
    stxi                      ; byte 0
    ghi  r1                   ; D ← R1[15:8]
    stxi                      ; byte 1
    mov  r7, r1
    lsri r7, 8
    lsri r7, 8
    glo  r7                   ; D ← R1[23:16]
    stxi                      ; byte 2
    ghi  r7                   ; D ← R1[31:24]
    stxi                      ; byte 3
    lsri r7, 8
    lsri r7, 8
    glo  r7                   ; D ← R1[39:32]
    stxi                      ; byte 4
    ghi  r7                   ; D ← R1[47:40]
    stxi                      ; byte 5
    lsri r7, 8
    lsri r7, 8
    glo  r7                   ; D ← R1[55:48]
    stxi                      ; byte 6
    ghi  r7                   ; D ← R1[63:56]
    stxi                      ; byte 7
    sex r2                    ; restore XSEL
    ; Update HERE
    ldi64 r11, var_here
    str r11, r0
    ; --- reloc tracking: immediate offset = old_HERE + 2 = R0 - 8 ---
    mov r1, r0
    subi r1, 8
    ldi64 r11, reloc_record
    call.l r11
    ret.l

; reloc_record: if relocation tracking is active, record an immediate offset.
;   R1 = byte address of the 64-bit immediate.
;   Clobbers: R0, R7, R11.
; The caller's buffer at _RELOC-BUF holds _RELOC-CAP entries.  An entry is
; stored only while the count is below that capacity, so a full buffer never
; writes past its end into the code being compiled.  The count still counts
; every immediate: a count above the capacity tells the caller how many
; entries it needed and that the ones past the capacity were not kept.
reloc_record:
    ldi64 r11, var_reloc_active
    ldn r7, r11
    cmpi r7, 0
    breq reloc_record_skip
    ldi64 r11, var_reloc_count
    ldn r7, r11               ; R7 = count
    ldi64 r11, var_reloc_cap
    ldn r0, r11               ; R0 = capacity in entries
    cmp r7, r0
    brcs reloc_record_count   ; count >= capacity (unsigned): keep nothing
    ; Store R1 at buf[count]
    ldi64 r11, var_reloc_buf
    ldn r0, r11               ; R0 = buf base
    mov r11, r7
    lsli r11, 3               ; count * 8
    add r0, r11               ; R0 = &buf[count]
    str r0, r1                ; buf[count] = offset
reloc_record_count:
    inc r7
    ldi64 r11, var_reloc_count
    str r11, r7               ; write back
reloc_record_skip:
    ret.l

; compile_literal: emit code to push R1 value onto data stack at HERE.
;   Emits: ldi64 r1, <val>; subi r14, 8; str r14, r1
;   ldi64 r1,val = 0xF0 0x60 0x10 <8 bytes LE> = 11 bytes
;   subi r14, 8  = 0x67 0xE0 0x08               = 3 bytes
;   str r14, r1  = 0x54 0xE1                     = 2 bytes
;   Total = 16 bytes
compile_literal:
    ldi64 r11, var_here
    ldn r0, r11               ; R0 = HERE
    ldi r7, 16
    ldi64 r11, dict_preflight
    call.l r11
    sex r0                    ; R(X) = HERE for STXI chain
    ; ldi64 r1: 0xF0 0x60 0x10
    ldi r7, 0xF0
    glo r7
    stxi
    ldi r7, 0x60
    glo r7
    stxi
    ldi r7, 0x10
    glo r7
    stxi
    ; 8 bytes of value (little-endian) via GLO/GHI
    glo  r1                   ; D ← R1[7:0]
    stxi                      ; byte 0
    ghi  r1                   ; D ← R1[15:8]
    stxi                      ; byte 1
    mov  r7, r1
    lsri r7, 8
    lsri r7, 8
    glo  r7                   ; D ← R1[23:16]
    stxi                      ; byte 2
    ghi  r7                   ; D ← R1[31:24]
    stxi                      ; byte 3
    lsri r7, 8
    lsri r7, 8
    glo  r7                   ; D ← R1[39:32]
    stxi                      ; byte 4
    ghi  r7                   ; D ← R1[47:40]
    stxi                      ; byte 5
    lsri r7, 8
    lsri r7, 8
    glo  r7                   ; D ← R1[55:48]
    stxi                      ; byte 6
    ghi  r7                   ; D ← R1[63:56]
    stxi                      ; byte 7
    ; subi r14, 8: 0x67 0xE0 0x08
    ldi r7, 0x67
    glo r7
    stxi
    ldi r7, 0xE0
    glo r7
    stxi
    ldi r7, 0x08
    glo r7
    stxi
    ; str r14, r1: 0x54 0xE1
    ldi r7, 0x54
    glo r7
    stxi
    ldi r7, 0xE1
    glo r7
    stxi
    sex r2                    ; restore XSEL
    ; Update HERE
    ldi64 r11, var_here
    str r11, r0
    ret.l

; compile_byte: emit one byte from R1 at HERE, advance HERE.
compile_byte:
    ldi64 r11, var_here
    ldn r0, r11
    ; compile_byte historically preserves R7.  ABORT" and other composite
    ; emitters retain fixup/data addresses there across a byte sequence.
    ; Save it on the return stack while R7 carries the preflight byte count;
    ; a dictionary THROW unwinds this scratch slot with its caller frame.
    subi r15, 8
    str r15, r7
    ldi r7, 1
    ldi64 r11, dict_preflight
    call.l r11
    ldn r7, r15
    addi r15, 8
    st.b r0, r1
    inc r0
    ldi64 r11, var_here
    str r11, r0
    ret.l

; compile_ret: emit ret.l (0E) at HERE, a compiled word's return.
;   Advances HERE by 1 byte.  does_runtime and w_constant count on it.
compile_ret:
    ldi64 r11, var_here
    ldn r0, r11
    ldi r7, 1
    ldi64 r11, dict_preflight
    call.l r11
    ldi r7, 0x0E
    st.b r0, r7               ; RET.L
    inc r0
    ldi64 r11, var_here
    str r11, r0
    ret.l

; =====================================================================
;  JIT Compiler — inline primitives & compact literals
; =====================================================================
;  When JIT is enabled (var_jit_enabled = 1), the compiler:
;    1. Inlines small primitives (DUP, DROP, +, @, etc.) instead of
;       emitting a 10-byte sep-r16+XT sequence per word reference.
;    2. Uses compact literal encodings for values 0–255 (8 bytes
;       instead of 16) and TRUE/-1 (9 bytes instead of 16).
;    3. Compiles a use of a CONSTANT, a VARIABLE or a CREATE'd word
;       without DOES> as the value it pushes (jit_push_value), except
;       while relocation tracking builds an image.
;    A compiled word returns with RET.L (compile_ret).
;
;  JIT-ON / JIT-OFF toggle at runtime.  JIT-STATS reports counters.
;  The inline table maps dictionary entry addresses to pre-assembled
;  native instruction sequences — the word body sans ret.l.
; =====================================================================

; ---------------------------------------------------------------------
;  jit_compile_word — inline primitive or fall back to compile_call
;  With peephole: checks for literal folds and bigram fusions.
;  Input:  R9 = dictionary entry pointer (from find_word)
;  Clobbers: R0, R1, R7, R11, R12, R13
; ---------------------------------------------------------------------
jit_compile_word:
    ; Check JIT enabled
    ldi64 r11, var_jit_enabled
    ldn r11, r11
    cmpi r11, 0
    lbreq jit_cw_fallback

    ; === PEEPHOLE FUSION CHECK ===
    ldi64 r11, var_jit_last_type
    ldn r0, r11
    cmpi r0, 0
    lbreq jit_cw_no_peep         ; type=0: nothing pending
    cmpi r0, 1
    lbreq jit_cw_lit_check       ; type=1: literal pending
    lbr jit_cw_bg_check          ; type=2: primitive pending

    ; --- Literal fold: lit(N) followed by ALU op ---
jit_cw_lit_check:
    ldi64 r0, d_plus
    cmp r9, r0
    lbreq jit_cw_fold_plus
    ldi64 r0, d_minus
    cmp r9, r0
    lbreq jit_cw_fold_minus
    ldi64 r0, d_and
    cmp r9, r0
    lbreq jit_cw_fold_and
    ldi64 r0, d_or
    cmp r9, r0
    lbreq jit_cw_fold_or
    ldi64 r0, d_xor
    cmp r9, r0
    lbreq jit_cw_fold_xor
    lbr jit_cw_no_peep            ; not foldable

jit_cw_fold_plus:
    ldi64 r11, var_jit_last_value
    ldn r1, r11
    ldi r0, 128
    cmp r1, r0
    lbrcs jit_cw_no_peep          ; r1 >= 128: can't ADDI
    ldi r7, 0x62                  ; ADDI opcode
    lbr jit_emit_lit_fold

jit_cw_fold_minus:
    ldi64 r11, var_jit_last_value
    ldn r1, r11
    ldi r0, 128
    cmp r1, r0
    lbrcs jit_cw_no_peep          ; r1 >= 128: can't SUBI
    ldi r7, 0x67                  ; SUBI opcode
    lbr jit_emit_lit_fold

jit_cw_fold_and:
    ldi64 r11, var_jit_last_value
    ldn r1, r11                   ; 0-255 always fits ANDI
    ldi r7, 0x63
    lbr jit_emit_lit_fold

jit_cw_fold_or:
    ldi64 r11, var_jit_last_value
    ldn r1, r11
    ldi r7, 0x64
    lbr jit_emit_lit_fold

jit_cw_fold_xor:
    ldi64 r11, var_jit_last_value
    ldn r1, r11
    ldi r7, 0x65
    lbr jit_emit_lit_fold

    ; --- Bigram check: prim(A) followed by prim(B) ---
jit_cw_bg_check:
    ldi64 r11, var_jit_last_value
    ldn r12, r11                  ; R12 = previous entry addr
    ; Save R9 on return stack
    subi r15, 8
    str r15, r9
    ldi64 r13, jit_bigram_table
jit_bg_scan:
    ldn r0, r13                   ; first entry in pair
    cmpi r0, 0
    lbreq jit_bg_not_found        ; sentinel
    cmp r0, r12
    lbrne jit_bg_skip
    ; First matches — check second
    addi r13, 8
    ldn r0, r13
    cmp r0, r9
    lbreq jit_bg_found
    ; Second doesn't match
    addi r13, 8
    ld.b r7, r13                  ; body length
    addi r13, 1
    add r13, r7
    lbr jit_bg_scan
jit_bg_skip:
    addi r13, 8                   ; skip first entry
    addi r13, 8                   ; skip second entry
    ld.b r7, r13                  ; body length
    addi r13, 1
    add r13, r7                   ; skip body
    lbr jit_bg_scan

jit_bg_not_found:
    ldn r9, r15
    addi r15, 8
    lbr jit_cw_no_peep

jit_bg_found:
    addi r13, 8                   ; skip second entry addr
    ld.b r12, r13                 ; R12 = fused body length
    addi r13, 1                   ; R13 → fused body bytes
    ; Compute bytes_saved adjustment:
    ;   prev emitted = current_HERE - last_here
    ;   adjustment = 10 + prev_emitted - fused_body
    ldi64 r11, var_here
    ldn r7, r11                   ; R7 = current HERE
    ldi64 r11, var_jit_last_here
    ldn r0, r11                   ; R0 = rewound HERE (pre-prev)
    mov r7, r12
    ldi64 r11, dict_preflight
    call.l r11
    ; Reload current HERE for the accounting below; preflight deliberately
    ; validated the rewound destination rather than this old endpoint.
    ldi64 r11, var_here
    ldn r7, r11
    sub r7, r0                    ; R7 = prev body size
    addi r7, 10                   ; + 10 (compile_call for current)
    sub r7, r12                   ; - fused body size
    ldi64 r11, var_jit_bytes_saved
    ldn r1, r11
    add r1, r7
    str r11, r1
    ; Copy fused body to rewound HERE (R0 = rewind point)
    cmpi r12, 0
    lbreq jit_bg_nop              ; zero-byte pairs (DUP DROP, SWAP SWAP)
    ldi r7, 0
jit_bg_copy:
    cmp r7, r12
    lbreq jit_bg_done
    mov r1, r13
    add r1, r7
    ld.b r1, r1
    mov r11, r0
    add r11, r7
    st.b r11, r1
    inc r7
    lbr jit_bg_copy
jit_bg_done:
    add r0, r12
jit_bg_nop:
    ; Update HERE
    ldi64 r11, var_here
    str r11, r0
    ; Stats: peepholes++
    ldi64 r11, var_jit_peepholes
    ldn r1, r11
    inc r1
    str r11, r1
    ; Clear peephole state
    ldi r1, 0
    ldi64 r11, var_jit_last_type
    str r11, r1
    ; Restore R9
    ldn r9, r15
    addi r15, 8
    ret.l

    ; === NORMAL INLINE FLOW ===
jit_cw_no_peep:
    ; Clear pending peephole state
    ldi r0, 0
    ldi64 r11, var_jit_last_type
    str r11, r0
    ; Save pre-emit HERE for future peephole check
    ldi64 r11, var_here
    ldn r0, r11
    ldi64 r11, var_jit_last_here
    str r11, r0

    ; Only the BIOS's own words, laid out from d_dup to latest_entry, are
    ; in the table; any other word skips the scan.
    ldi64 r0, latest_entry
    cmp r9, r0
    lbrgt jit_cw_no_table
    ldi64 r0, d_dup
    cmp r9, r0
    lbrcc jit_cw_no_table

    ; Save entry pointer on return stack
    subi r15, 8
    str r15, r9

    ; Scan inline table for matching entry address
    ldi64 r13, jit_inline_table
jit_cw_scan:
    ldn r0, r13                       ; 8-byte table entry address
    cmpi r0, 0
    lbreq jit_cw_not_found            ; sentinel → not in table
    cmp r0, r9
    lbreq jit_cw_found
    ; Skip past this entry: +8 (addr) + 1 (len) + body_len
    addi r13, 8
    ld.b r7, r13                      ; body length
    addi r13, 1
    add r13, r7
    lbr jit_cw_scan

jit_cw_found:
    addi r13, 8                       ; past address
    ld.b r12, r13                     ; R12 = body length
    addi r13, 1                       ; R13 → body bytes

    ; Copy body bytes to HERE
    ldi64 r11, var_here
    ldn r0, r11                       ; R0 = HERE
    mov r7, r12
    ldi64 r11, dict_preflight
    call.l r11
    ldi r7, 0
jit_cw_copy:
    cmp r7, r12
    lbreq jit_cw_done
    mov r1, r13
    add r1, r7
    ld.b r1, r1                       ; byte from inline table
    mov r11, r0
    add r11, r7
    st.b r11, r1                      ; store at HERE + offset
    inc r7
    lbr jit_cw_copy

jit_cw_done:
    ; Advance HERE
    add r0, r12
    ldi64 r11, var_here
    str r11, r0
    ; Stats: inlines++
    ldi64 r11, var_jit_inlines
    ldn r1, r11
    inc r1
    str r11, r1
    ; bytes_saved += (10 - body_length)  [Phase 3: compile_call = 10]
    ldi r1, 10
    sub r1, r12
    ldi64 r11, var_jit_bytes_saved
    ldn r0, r11
    add r0, r1
    str r11, r0
    ; Set peephole state: type=2 (inlined prim), value=entry addr
    ldn r9, r15                       ; peek entry ptr from return stack
    ldi r1, 2
    ldi64 r11, var_jit_last_type
    str r11, r1
    ldi64 r11, var_jit_last_value
    str r11, r9
    ; Restore R9 and return
    addi r15, 8
    ret.l

jit_cw_not_found:
    ldn r9, r15
    addi r15, 8
jit_cw_no_table:
    ; A word that only pushes a value fixed when it was made (a CONSTANT,
    ; a VARIABLE, a CREATE'd word without DOES>) compiles as that value,
    ; which a following + - AND OR XOR can then fold.
    ldi64 r11, jit_push_value
    call.l r11
    cmpi r0, 0
    lbreq jit_cw_fallback
    ldi64 r11, jit_compile_literal
    call.l r11
    ; Stats: one more inline.  jit_compile_literal counted its bytes
    ; against a 16-byte literal; the use it replaces was a 10-byte call.
    ldi64 r11, var_jit_inlines
    ldn r1, r11
    inc r1
    str r11, r1
    ldi64 r11, var_jit_bytes_saved
    ldn r1, r11
    subi r1, 6
    str r11, r1
    ret.l
jit_cw_fallback:
    ; Clear peephole state (non-inlinable word)
    ldi r0, 0
    ldi64 r11, var_jit_last_type
    str r11, r0
    ; Normal path: entry_to_code → compile_call
    ldi64 r11, entry_to_code
    call.l r11
    mov r1, r9
    ldi64 r11, compile_call
    call.l r11
    ret.l

; ---------------------------------------------------------------------
;  jit_push_value — the value a word pushes, when its use can be compiled
;  as that value.
;  A CONSTANT's code is ldi64 r1, v; subi r14, 8; str r14, r1; ret.l
;  (F0 60 10 <v> 67 E0 08 54 E1 0E).  A VARIABLE's code, and a CREATE'd
;  word's until DOES> patches it, is the same: its v is its data address.
;  Such a word only pushes v, and v cannot change: CONSTANT has no data
;  field, a created word's data address is fixed when it is made, and
;  DOES> patches only the word its defining word has just created, before
;  any use of it is compiled.  DOES> rewrites offset 16, VALUE's code has
;  ldn r1, r1 at offset 11, and a colon word whose body is one 64-bit
;  literal pushes that literal too.  A constant compiled before returns
;  became RET.L ends in sep r17 instead; it stays a call.
;  While relocation tracking is on an image is being built: its uses stay
;  calls, which the image records and moves, and binimg checks the
;  constants they reach.
;  Input:  R9 = dictionary entry.  Output: R0 = 1 and R1 = v, or R0 = 0.
;  Preserves R9.  Clobbers R1, R7, R11, R12, R13.
; ---------------------------------------------------------------------
jit_push_value:
    ldi r0, 0
    ldi64 r11, var_reloc_active
    ldn r11, r11
    cmpi r11, 0
    lbrne jpv_done
    ; R12 = code: the entry, its link and flags+length byte, its name
    mov r12, r9
    addi r12, 8
    ld.b r11, r12
    andi r11, 0x7F
    inc r12
    add r12, r11
    ; The shape's bytes, as (offset, byte) pairs ending at 0xFF
    ldi64 r13, jit_push_shape
jpv_cmp:
    ld.b r11, r13
    ldi r7, 0xFF
    cmp r11, r7
    lbreq jpv_value
    mov r7, r12
    add r7, r11
    ld.b r7, r7               ; the code's byte
    inc r13
    ld.b r11, r13             ; the shape's byte
    inc r13
    cmp r11, r7
    lbrne jpv_done
    lbr jpv_cmp
jpv_value:
    ; R1 = the little-endian immediate at code+3, read a byte at a time
    ldi r1, 0
    ldi r7, 8
jpv_byte:
    lsli r1, 8
    mov r13, r12
    addi r13, 2
    add r13, r7
    ld.b r11, r13
    or r1, r11
    dec r7
    cmpi r7, 0
    lbrne jpv_byte
    ldi r0, 1
jpv_done:
    ret.l

jit_push_shape:
    .db 0, 0xF0, 1, 0x60, 2, 0x10
    .db 11, 0x67, 12, 0xE0, 13, 0x08, 14, 0x54, 15, 0xE1, 16, 0x0E
    .db 0xFF

; ---------------------------------------------------------------------
;  jit_emit_lit_fold — emit fused lit + ALU (7 bytes)
;  Input:  R7 = immediate opcode (ADDI=0x62/SUBI=0x67/ANDI=0x63/
;          ORI=0x64/XORI=0x65), R1 = immediate value
;  Clobbers: R0, R1, R7, R11
; ---------------------------------------------------------------------
jit_emit_lit_fold:
    ; Rewind HERE to before the literal
    ldi64 r11, var_jit_last_here
    ldn r0, r11                   ; R0 = rewound HERE
    subi r15, 8
    str r15, r7                   ; preserve ALU opcode
    ldi r7, 7
    ldi64 r11, dict_preflight
    call.l r11
    ldn r7, r15
    addi r15, 8
    ; Emit: ldn r1, r14 → 50 1E
    ldi r11, 0x50
    st.b r0, r11
    inc r0
    ldi r11, 0x1E
    st.b r0, r11
    inc r0
    ; Emit: <op> r1, imm → XX 10 NN
    st.b r0, r7                   ; opcode byte
    inc r0
    ldi r11, 0x10                 ; register: R1
    st.b r0, r11
    inc r0
    st.b r0, r1                   ; immediate value
    inc r0
    ; Emit: str r14, r1 → 54 E1
    ldi r11, 0x54
    st.b r0, r11
    inc r0
    ldi r11, 0xE1
    st.b r0, r11
    inc r0
    ; Update HERE
    ldi64 r11, var_here
    str r11, r0
    ; bytes_saved: compact lit saved 8, fold total saves 26-7=19, net +11
    ;   (Phase 3: no-JIT = compile_literal(16) + compile_call(10) = 26)
    ldi64 r11, var_jit_bytes_saved
    ldn r0, r11
    addi r0, 11
    str r11, r0
    ; Stats: folds++
    ldi64 r11, var_jit_folds
    ldn r0, r11
    inc r0
    str r11, r0
    ; Clear peephole state
    ldi r0, 0
    ldi64 r11, var_jit_last_type
    str r11, r0
    ret.l

; ---------------------------------------------------------------------
;  jit_compile_literal — compact encoding for small values
;  Input:  R1 = value to push
;  Clobbers: R0, R7, R11
; ---------------------------------------------------------------------
jit_compile_literal:
    ldi64 r11, var_jit_enabled
    ldn r11, r11
    cmpi r11, 0
    lbreq jit_cl_full

    ; Save pre-emit HERE for potential peephole rewind
    ldi64 r11, var_here
    ldn r0, r11
    ldi64 r11, var_jit_last_here
    str r11, r0

    ; Check 0 ≤ value ≤ 255  (unsigned 8-bit)
    mov r0, r1
    lsri r0, 8
    cmpi r0, 0
    lbrne jit_cl_neg

    ; --- Compact: ldi r1, imm8 + push = 8 bytes (saves 8) ---
    ldi64 r11, var_here
    ldn r0, r11                       ; R0 = HERE
    ldi r7, 8
    ldi64 r11, dict_preflight
    call.l r11
    ; ldi r1, imm8:  60 10 XX
    ldi r7, 0x60
    st.b r0, r7
    inc r0
    ldi r7, 0x10
    st.b r0, r7
    inc r0
    st.b r0, r1                       ; imm8 value
    inc r0
    ; subi r14, 8:  67 E0 08
    ldi r7, 0x67
    st.b r0, r7
    inc r0
    ldi r7, 0xE0
    st.b r0, r7
    inc r0
    ldi r7, 0x08
    st.b r0, r7
    inc r0
    ; str r14, r1:  54 E1
    ldi r7, 0x54
    st.b r0, r7
    inc r0
    ldi r7, 0xE1
    st.b r0, r7
    inc r0
    ; Update HERE
    ldi64 r11, var_here
    str r11, r0
    ; Stats: saved 8 bytes
    ldi64 r11, var_jit_bytes_saved
    ldn r0, r11
    addi r0, 8
    str r11, r0
    ; Set peephole state: type=1 (literal), value=R1
    ldi r0, 1
    ldi64 r11, var_jit_last_type
    str r11, r0
    ldi64 r11, var_jit_last_value
    str r11, r1
    ret.l

jit_cl_neg:
    ; Check for -1 (TRUE flag, 0xFFFFFFFFFFFFFFFF)
    ldi64 r0, 0xFFFFFFFFFFFFFFFF
    cmp r1, r0
    lbrne jit_cl_full

    ; --- TRUE: ldi r1,0; dec r1; push = 9 bytes (saves 7) ---
    ldi64 r11, var_here
    ldn r0, r11                       ; R0 = HERE
    ldi r7, 9
    ldi64 r11, dict_preflight
    call.l r11
    ; ldi r1, 0:  60 10 00
    ldi r7, 0x60
    st.b r0, r7
    inc r0
    ldi r7, 0x10
    st.b r0, r7
    inc r0
    ldi r7, 0x00
    st.b r0, r7
    inc r0
    ; dec r1:  21
    ldi r7, 0x21
    st.b r0, r7
    inc r0
    ; subi r14, 8:  67 E0 08
    ldi r7, 0x67
    st.b r0, r7
    inc r0
    ldi r7, 0xE0
    st.b r0, r7
    inc r0
    ldi r7, 0x08
    st.b r0, r7
    inc r0
    ; str r14, r1:  54 E1
    ldi r7, 0x54
    st.b r0, r7
    inc r0
    ldi r7, 0xE1
    st.b r0, r7
    inc r0
    ; Update HERE
    ldi64 r11, var_here
    str r11, r0
    ; Stats: saved 7 bytes
    ldi64 r11, var_jit_bytes_saved
    ldn r0, r11
    addi r0, 7
    str r11, r0
    ; Clear peephole state (TRUE/-1 not foldable)
    ldi r0, 0
    ldi64 r11, var_jit_last_type
    str r11, r0
    ret.l

jit_cl_full:
    ; Clear peephole state (large literal not foldable)
    ldi r0, 0
    ldi64 r11, var_jit_last_type
    str r11, r0
    ; Fall back to standard 16-byte compile_literal
    ldi64 r11, compile_literal
    call.l r11
    ret.l

; ---------------------------------------------------------------------
;  JIT control word implementations
; ---------------------------------------------------------------------
w_jit_on:
    ldi r1, 1
    ldi64 r11, var_jit_enabled
    str r11, r1
    ret.l

w_jit_off:
    ldi r1, 0
    ldi64 r11, var_jit_enabled
    str r11, r1
    ret.l

w_jit_reset:
    ldi r1, 0
    ldi64 r11, var_jit_inlines
    str r11, r1
    ldi64 r11, var_jit_bytes_saved
    str r11, r1
    ldi64 r11, var_jit_folds
    str r11, r1
    ldi64 r11, var_jit_peepholes
    str r11, r1
    ldi64 r11, var_jit_last_type
    str r11, r1
    ret.l

w_jit_stats:
    ldi64 r10, str_jit_hdr
    ldi64 r11, print_str
    call.l r11
    ldi64 r11, var_jit_inlines
    ldn r1, r11
    ldi64 r11, print_hex32
    call.l r11
    ldi64 r10, str_jit_mid1
    ldi64 r11, print_str
    call.l r11
    ldi64 r11, var_jit_folds
    ldn r1, r11
    ldi64 r11, print_hex32
    call.l r11
    ldi64 r10, str_jit_mid2
    ldi64 r11, print_str
    call.l r11
    ldi64 r11, var_jit_peepholes
    ldn r1, r11
    ldi64 r11, print_hex32
    call.l r11
    ldi64 r10, str_jit_mid3
    ldi64 r11, print_str
    call.l r11
    ldi64 r11, var_jit_bytes_saved
    ldn r1, r11
    ldi64 r11, print_hex32
    call.l r11
    ldi64 r10, str_jit_tail
    ldi64 r11, print_str
    call.l r11
    ret.l

; ---------------------------------------------------------------------
;  JIT Inline Table
;  Format: [entry_addr : 8][body_len : 1][body_bytes : N]
;  Terminated by entry_addr = 0.
;  Words sorted by how often KDOS and the Desktop's modules compile them,
;  so the scan meets the common ones first.  A body's branches are
;  relative and stay inside it, so its bytes run wherever they are copied.
;  Most bodies are the BIOS word's own, without its ret.l; the comment
;  on an entry says where one differs.
; ---------------------------------------------------------------------
jit_inline_table:
    ; --- @ ( addr -- val )  6 bytes ---
    .dq d_fetch
    .db 6
    .db 0x50, 0x1E                         ; ldn r1, r14
    .db 0x50, 0x01                         ; ldn r0, r1
    .db 0x54, 0xE0                         ; str r14, r0

    ; --- ! ( val addr -- )  12 bytes ---
    .dq d_store
    .db 12
    .db 0x50, 0x1E                         ; ldn r1, r14
    .db 0x62, 0xE0, 0x08                  ; addi r14, 8
    .db 0x50, 0x0E                         ; ldn r0, r14
    .db 0x62, 0xE0, 0x08                  ; addi r14, 8
    .db 0x54, 0x10                         ; str r1, r0

    ; --- DUP ( a -- a a )  7 bytes ---
    .dq d_dup
    .db 7
    .db 0x50, 0x1E                         ; ldn r1, r14
    .db 0x67, 0xE0, 0x08                  ; subi r14, 8
    .db 0x54, 0xE1                         ; str r14, r1

    ; --- DROP ( a -- )  3 bytes ---
    .dq d_drop
    .db 3
    .db 0x62, 0xE0, 0x08                  ; addi r14, 8

    ; --- + ( a b -- a+b )  11 bytes ---
    .dq d_plus
    .db 11
    .db 0x50, 0x1E                         ; ldn r1, r14
    .db 0x62, 0xE0, 0x08                  ; addi r14, 8
    .db 0x50, 0x0E                         ; ldn r0, r14
    .db 0x70, 0x01                         ; add r0, r1
    .db 0x54, 0xE0                         ; str r14, r0

    ; --- 0= ( x -- flag )  dec makes the true flag  13 bytes ---
    .dq d_0eq
    .db 13
    .db 0x50, 0x1E                             ; ldn r1, r14
    .db 0x60, 0x00, 0x00                       ; ldi r0, 0
    .db 0x66, 0x10, 0x00                       ; cmpi r1, 0
    .db 0x32, 0x01                             ; brne .s
    .db 0x20                                   ; dec r0
    .db 0x54, 0xE0                             ; str r14, r0

    ; --- = ( a b -- flag )  17 bytes ---
    .dq d_equal
    .db 17
    .db 0x50, 0x1E                             ; ldn r1, r14
    .db 0x62, 0xE0, 0x08                       ; addi r14, 8
    .db 0x50, 0x7E                             ; ldn r7, r14
    .db 0x60, 0x00, 0x00                       ; ldi r0, 0
    .db 0x77, 0x71                             ; cmp r7, r1
    .db 0x32, 0x01                             ; brne .s
    .db 0x20                                   ; dec r0
    .db 0x54, 0xE0                             ; str r14, r0

    ; --- 2DROP ( a b -- )  3 bytes ---
    .dq d_2drop
    .db 3
    .db 0x62, 0xE0, 0x10                  ; addi r14, 16

    ; --- OVER ( a b -- a b a )  12 bytes ---
    .dq d_over
    .db 12
    .db 0x78, 0xBE                         ; mov r11, r14
    .db 0x62, 0xB0, 0x08                  ; addi r11, 8
    .db 0x50, 0x1B                         ; ldn r1, r11
    .db 0x67, 0xE0, 0x08                  ; subi r14, 8
    .db 0x54, 0xE1                         ; str r14, r1

    ; --- SWAP ( a b -- b a )  13 bytes ---
    .dq d_swap
    .db 13
    .db 0x50, 0x1E                         ; ldn r1, r14
    .db 0x78, 0xBE                         ; mov r11, r14
    .db 0x62, 0xB0, 0x08                  ; addi r11, 8
    .db 0x50, 0x0B                         ; ldn r0, r11
    .db 0x54, 0xE0                         ; str r14, r0
    .db 0x54, 0xB1                         ; str r11, r1

    ; --- AND ( a b -- a&b )  11 bytes ---
    .dq d_and
    .db 11
    .db 0x50, 0x1E                         ; ldn r1, r14
    .db 0x62, 0xE0, 0x08                  ; addi r14, 8
    .db 0x50, 0x0E                         ; ldn r0, r14
    .db 0x74, 0x01                         ; and r0, r1
    .db 0x54, 0xE0                         ; str r14, r0

    ; --- OR ( a b -- a|b )  11 bytes ---
    .dq d_or
    .db 11
    .db 0x50, 0x1E                         ; ldn r1, r14
    .db 0x62, 0xE0, 0x08                  ; addi r14, 8
    .db 0x50, 0x0E                         ; ldn r0, r14
    .db 0x75, 0x01                         ; or r0, r1
    .db 0x54, 0xE0                         ; str r14, r0

    ; --- <> ( a b -- flag )  17 bytes ---
    .dq d_not_equal
    .db 17
    .db 0x50, 0x1E                             ; ldn r1, r14
    .db 0x62, 0xE0, 0x08                       ; addi r14, 8
    .db 0x50, 0x7E                             ; ldn r7, r14
    .db 0x60, 0x00, 0x00                       ; ldi r0, 0
    .db 0x77, 0x71                             ; cmp r7, r1
    .db 0x31, 0x01                             ; breq .s
    .db 0x20                                   ; dec r0
    .db 0x54, 0xE0                             ; str r14, r0

    ; --- PICK ( xu .. x0 u -- xu .. x0 xu )  18 bytes ---
    .dq d_pick
    .db 18
    .db 0x50, 0x1E                             ; ldn r1, r14
    .db 0x62, 0xE0, 0x08                       ; addi r14, 8
    .db 0x68, 0x13                             ; lsli r1, 3
    .db 0x78, 0xBE                             ; mov r11, r14
    .db 0x70, 0xB1                             ; add r11, r1
    .db 0x50, 0x1B                             ; ldn r1, r11
    .db 0x67, 0xE0, 0x08                       ; subi r14, 8
    .db 0x54, 0xE1                             ; str r14, r1

    ; --- ?DUP ( x -- 0 | x x )  12 bytes ---
    .dq d_qdup
    .db 12
    .db 0x50, 0x1E                             ; ldn r1, r14
    .db 0x66, 0x10, 0x00                       ; cmpi r1, 0
    .db 0x31, 0x05                             ; breq .s
    .db 0x67, 0xE0, 0x08                       ; subi r14, 8
    .db 0x54, 0xE1                             ; str r14, r1

    ; --- I ( -- n )  the loop index at RSP+0: no return addresses above it  7 bytes ---
    .dq d_i
    .db 7
    .db 0x50, 0x1F                             ; ldn r1, r15
    .db 0x67, 0xE0, 0x08                       ; subi r14, 8
    .db 0x54, 0xE1                             ; str r14, r1

    ; --- * ( a b -- a*b )  11 bytes ---
    .dq d_star
    .db 11
    .db 0x50, 0x1E                             ; ldn r1, r14
    .db 0x62, 0xE0, 0x08                       ; addi r14, 8
    .db 0x50, 0x0E                             ; ldn r0, r14
    .db 0xC0, 0x01                             ; mul r0, r1
    .db 0x54, 0xE0                             ; str r14, r0

    ; --- NIP ( a b -- b )  7 bytes ---
    .dq d_nip
    .db 7
    .db 0x50, 0x1E                         ; ldn r1, r14
    .db 0x62, 0xE0, 0x08                  ; addi r14, 8
    .db 0x54, 0xE1                         ; str r14, r1

    ; --- +! ( n addr -- )  r0 where the BIOS uses r9  16 bytes ---
    .dq d_plus_store
    .db 16
    .db 0x50, 0x1E                             ; ldn r1, r14
    .db 0x62, 0xE0, 0x08                       ; addi r14, 8
    .db 0x50, 0x7E                             ; ldn r7, r14
    .db 0x62, 0xE0, 0x08                       ; addi r14, 8
    .db 0x50, 0x01                             ; ldn r0, r1
    .db 0x70, 0x07                             ; add r0, r7
    .db 0x54, 0x10                             ; str r1, r0

    ; --- - ( a b -- a-b )  11 bytes ---
    .dq d_minus
    .db 11
    .db 0x50, 0x1E                         ; ldn r1, r14
    .db 0x62, 0xE0, 0x08                  ; addi r14, 8
    .db 0x50, 0x0E                         ; ldn r0, r14
    .db 0x72, 0x01                         ; sub r0, r1
    .db 0x54, 0xE0                         ; str r14, r0

    ; --- 2DUP ( a b -- a b a b )  19 bytes ---
    .dq d_2dup
    .db 19
    .db 0x50, 0x1E                             ; ldn r1, r14
    .db 0x78, 0xBE                             ; mov r11, r14
    .db 0x62, 0xB0, 0x08                       ; addi r11, 8
    .db 0x50, 0x0B                             ; ldn r0, r11
    .db 0x67, 0xE0, 0x08                       ; subi r14, 8
    .db 0x54, 0xE0                             ; str r14, r0
    .db 0x67, 0xE0, 0x08                       ; subi r14, 8
    .db 0x54, 0xE1                             ; str r14, r1

    ; --- C@ ( addr -- c )  6 bytes ---
    .dq d_cfetch
    .db 6
    .db 0x50, 0x1E                             ; ldn r1, r14
    .db 0x56, 0x01                             ; ld.b r0, r1
    .db 0x54, 0xE0                             ; str r14, r0

    ; --- 1+ ( n -- n+1 )  5 bytes ---
    .dq d_1plus
    .db 5
    .db 0x50, 0x1E                             ; ldn r1, r14
    .db 0x11                                   ; inc r1
    .db 0x54, 0xE1                             ; str r14, r1

    ; --- U> ( a b -- flag )  G clear: a <= b  17 bytes ---
    .dq d_u_gt
    .db 17
    .db 0x50, 0x1E                             ; ldn r1, r14
    .db 0x62, 0xE0, 0x08                       ; addi r14, 8
    .db 0x50, 0x7E                             ; ldn r7, r14
    .db 0x60, 0x00, 0x00                       ; ldi r0, 0
    .db 0x77, 0x71                             ; cmp r7, r1
    .db 0x3A, 0x01                             ; brle .s
    .db 0x20                                   ; dec r0
    .db 0x54, 0xE0                             ; str r14, r0

    ; --- 0< ( x -- flag )  N from cmpi, where the BIOS shifts out the sign  13 bytes ---
    .dq d_0lt
    .db 13
    .db 0x50, 0x1E                             ; ldn r1, r14
    .db 0x60, 0x00, 0x00                       ; ldi r0, 0
    .db 0x66, 0x10, 0x00                       ; cmpi r1, 0
    .db 0x36, 0x01                             ; brpl .s
    .db 0x20                                   ; dec r0
    .db 0x54, 0xE0                             ; str r14, r0

    ; --- < ( a b -- flag )  N xor V, by branches where the BIOS reads the flags CSR  24 bytes ---
    .dq d_less
    .db 24
    .db 0x50, 0x1E                             ; ldn r1, r14
    .db 0x62, 0xE0, 0x08                       ; addi r14, 8
    .db 0x50, 0x7E                             ; ldn r7, r14
    .db 0x60, 0x00, 0x00                       ; ldi r0, 0
    .db 0x77, 0x71                             ; cmp r7, r1
    .db 0x37, 0x05                             ; brvs .v
    .db 0x36, 0x06                             ; brpl .s
    .db 0x20                                   ; dec r0
    .db 0x30, 0x03                             ; br .s
    .db 0x35, 0x01                             ; brmi .s
    .db 0x20                                   ; dec r0
    .db 0x54, 0xE0                             ; str r14, r0

    ; --- ROT ( a b c -- b c a )  22 bytes ---
    .dq d_rot
    .db 22
    .db 0x50, 0x1E                             ; ldn r1, r14
    .db 0x78, 0xBE                             ; mov r11, r14
    .db 0x62, 0xB0, 0x08                       ; addi r11, 8
    .db 0x50, 0x0B                             ; ldn r0, r11
    .db 0x78, 0x7E                             ; mov r7, r14
    .db 0x62, 0x70, 0x10                       ; addi r7, 16
    .db 0x50, 0xD7                             ; ldn r13, r7
    .db 0x54, 0xED                             ; str r14, r13
    .db 0x54, 0xB1                             ; str r11, r1
    .db 0x54, 0x70                             ; str r7, r0

    ; --- U< ( a b -- flag )  carry set: a >= b  17 bytes ---
    .dq d_u_lt
    .db 17
    .db 0x50, 0x1E                             ; ldn r1, r14
    .db 0x62, 0xE0, 0x08                       ; addi r14, 8
    .db 0x50, 0x7E                             ; ldn r7, r14
    .db 0x60, 0x00, 0x00                       ; ldi r0, 0
    .db 0x77, 0x71                             ; cmp r7, r1
    .db 0x33, 0x01                             ; brcs .s
    .db 0x20                                   ; dec r0
    .db 0x54, 0xE0                             ; str r14, r0

    ; --- 0<> ( x -- flag )  13 bytes ---
    .dq d_zero_ne
    .db 13
    .db 0x50, 0x1E                             ; ldn r1, r14
    .db 0x60, 0x00, 0x00                       ; ldi r0, 0
    .db 0x66, 0x10, 0x00                       ; cmpi r1, 0
    .db 0x31, 0x01                             ; breq .s
    .db 0x20                                   ; dec r0
    .db 0x54, 0xE0                             ; str r14, r0

    ; --- 0> ( x -- flag )  neither zero nor negative  15 bytes ---
    .dq d_zero_gt
    .db 15
    .db 0x50, 0x1E                             ; ldn r1, r14
    .db 0x60, 0x00, 0x00                       ; ldi r0, 0
    .db 0x66, 0x10, 0x00                       ; cmpi r1, 0
    .db 0x31, 0x03                             ; breq .s
    .db 0x35, 0x01                             ; brmi .s
    .db 0x20                                   ; dec r0
    .db 0x54, 0xE0                             ; str r14, r0

    ; --- 1- ( n -- n-1 )  5 bytes ---
    .dq d_1minus
    .db 5
    .db 0x50, 0x1E                             ; ldn r1, r14
    .db 0x21                                   ; dec r1
    .db 0x54, 0xE1                             ; str r14, r1

    ; --- >= ( a b -- flag )  not N xor V  24 bytes ---
    .dq d_gte
    .db 24
    .db 0x50, 0x1E                             ; ldn r1, r14
    .db 0x62, 0xE0, 0x08                       ; addi r14, 8
    .db 0x50, 0x7E                             ; ldn r7, r14
    .db 0x60, 0x00, 0x00                       ; ldi r0, 0
    .db 0x77, 0x71                             ; cmp r7, r1
    .db 0x37, 0x05                             ; brvs .v
    .db 0x35, 0x06                             ; brmi .s
    .db 0x20                                   ; dec r0
    .db 0x30, 0x03                             ; br .s
    .db 0x36, 0x01                             ; brpl .s
    .db 0x20                                   ; dec r0
    .db 0x54, 0xE0                             ; str r14, r0

    ; --- FALSE ( -- 0 )  8 bytes ---
    .dq d_false
    .db 8
    .db 0x60, 0x10, 0x00                       ; ldi r1, 0
    .db 0x67, 0xE0, 0x08                       ; subi r14, 8
    .db 0x54, 0xE1                             ; str r14, r1

    ; --- CELLS ( n -- n*8 )  6 bytes ---
    .dq d_cells
    .db 6
    .db 0x50, 0x1E                         ; ldn r1, r14
    .db 0x68, 0x13                         ; lsli r1, 3
    .db 0x54, 0xE1                         ; str r14, r1

    ; --- C! ( c addr -- )  12 bytes ---
    .dq d_cstore
    .db 12
    .db 0x50, 0x1E                             ; ldn r1, r14
    .db 0x62, 0xE0, 0x08                       ; addi r14, 8
    .db 0x50, 0x0E                             ; ldn r0, r14
    .db 0x62, 0xE0, 0x08                       ; addi r14, 8
    .db 0x57, 0x10                             ; st.b r1, r0

    ; --- RSHIFT ( x u -- x>>u )  11 bytes ---
    .dq d_rshift
    .db 11
    .db 0x50, 0x1E                             ; ldn r1, r14
    .db 0x62, 0xE0, 0x08                       ; addi r14, 8
    .db 0x50, 0x0E                             ; ldn r0, r14
    .db 0x7C, 0x01                             ; shr r0, r1
    .db 0x54, 0xE0                             ; str r14, r0

    ; --- INVERT ( a -- ~a )  6 bytes ---
    .dq d_invert
    .db 6
    .db 0x50, 0x1E                         ; ldn r1, r14
    .db 0x79, 0x11                         ; not r1, r1
    .db 0x54, 0xE1                         ; str r14, r1

    ; --- LSHIFT ( x u -- x<<u )  11 bytes ---
    .dq d_lshift
    .db 11
    .db 0x50, 0x1E                             ; ldn r1, r14
    .db 0x62, 0xE0, 0x08                       ; addi r14, 8
    .db 0x50, 0x0E                             ; ldn r0, r14
    .db 0x7B, 0x01                             ; shl r0, r1
    .db 0x54, 0xE0                             ; str r14, r0

    ; --- TRUE ( -- -1 )  9 bytes ---
    .dq d_true
    .db 9
    .db 0x60, 0x10, 0x00                       ; ldi r1, 0
    .db 0x21                                   ; dec r1
    .db 0x67, 0xE0, 0x08                       ; subi r14, 8
    .db 0x54, 0xE1                             ; str r14, r1

    ; --- NEGATE ( n -- -n )  6 bytes ---
    .dq d_negate
    .db 6
    .db 0x50, 0x1E                         ; ldn r1, r14
    .db 0x7A, 0x11                         ; neg r1, r1
    .db 0x54, 0xE1                         ; str r14, r1

    ; --- 2* ( n -- 2n )  6 bytes ---
    .dq d_two_star
    .db 6
    .db 0x50, 0x1E                             ; ldn r1, r14
    .db 0x68, 0x11                             ; lsli r1, 1
    .db 0x54, 0xE1                             ; str r14, r1

    ; --- XOR ( a b -- a^b )  11 bytes ---
    .dq d_xor
    .db 11
    .db 0x50, 0x1E                         ; ldn r1, r14
    .db 0x62, 0xE0, 0x08                  ; addi r14, 8
    .db 0x50, 0x0E                         ; ldn r0, r14
    .db 0x76, 0x01                         ; xor r0, r1
    .db 0x54, 0xE0                         ; str r14, r0

    ; --- 2/ ( n -- n/2 )  arithmetic  6 bytes ---
    .dq d_two_slash
    .db 6
    .db 0x50, 0x1E                             ; ldn r1, r14
    .db 0x6A, 0x11                             ; asri r1, 1
    .db 0x54, 0xE1                             ; str r14, r1

    ; --- CELL+ ( a -- a+8 )  7 bytes ---
    .dq d_cell_plus
    .db 7
    .db 0x50, 0x1E                         ; ldn r1, r14
    .db 0x62, 0x10, 0x08                  ; addi r1, 8
    .db 0x54, 0xE1                         ; str r14, r1

    ; --- >BODY ( xt -- addr )  7 bytes ---
    .dq d_to_body
    .db 7
    .db 0x50, 0x1E                         ; ldn r1, r14
    .db 0x62, 0x10, 0x1E                  ; addi r1, 30
    .db 0x54, 0xE1                         ; str r14, r1

    ; --- Sentinel ---
    .dq 0

; ---------------------------------------------------------------------
;  JIT Bigram Table
;  Format: [entry1:8][entry2:8][body_len:1][body:N]
;  Terminated by entry1 = 0.
;  Peephole pairs sorted by most profitable first.
; ---------------------------------------------------------------------
jit_bigram_table:
    ; --- DUP + → double TOS  (6 bytes, saves 12) ---
    .dq d_dup
    .dq d_plus
    .db 6
    .db 0x50, 0x1E                         ; ldn r1, r14
    .db 0x70, 0x11                         ; add r1, r1
    .db 0x54, 0xE1                         ; str r14, r1

    ; --- SWAP DROP → NIP  (7 bytes, saves 9) ---
    .dq d_swap
    .dq d_drop
    .db 7
    .db 0x50, 0x1E                         ; ldn r1, r14
    .db 0x62, 0xE0, 0x08                  ; addi r14, 8
    .db 0x54, 0xE1                         ; str r14, r1

    ; --- DUP @ → copy + fetch  (9 bytes, saves 4) ---
    .dq d_dup
    .dq d_fetch
    .db 9
    .db 0x50, 0x1E                         ; ldn r1, r14
    .db 0x50, 0x01                         ; ldn r0, r1
    .db 0x67, 0xE0, 0x08                  ; subi r14, 8
    .db 0x54, 0xE0                         ; str r14, r0

    ; --- OVER + → add NOS to TOS  (13 bytes, saves 10) ---
    .dq d_over
    .dq d_plus
    .db 13
    .db 0x78, 0xBE                         ; mov r11, r14
    .db 0x62, 0xB0, 0x08                  ; addi r11, 8
    .db 0x50, 0x0B                         ; ldn r0, r11
    .db 0x50, 0x1E                         ; ldn r1, r14
    .db 0x70, 0x10                         ; add r1, r0
    .db 0x54, 0xE1                         ; str r14, r1

    ; --- DUP DROP → nop  (0 bytes, saves 10) ---
    .dq d_dup
    .dq d_drop
    .db 0

    ; --- SWAP SWAP → nop  (0 bytes, saves 26) ---
    .dq d_swap
    .dq d_swap
    .db 0

    ; --- Sentinel ---
    .dq 0

; =====================================================================
;  : (colon) — begin a new word definition
; =====================================================================
;  Creates dict entry: [link:8][flags+len:1][name:N]
;  Then sets STATE=1 (compiling).  Code starts at HERE after the header.
;  The name stays hidden until ; publishes it, as standard Forth and the
;  simulator have it: inside the body the search finds an earlier word of
;  that name, and RECURSE reaches this one through var_def_entry.

w_colon:
    ; Guard: reject if already compiling
    ldi64 r11, var_state
    ldn r11, r11
    cmpi r11, 0
    breq w_colon_not_compiling
    ldi64 r10, str_nested_def
    ldi64 r11, print_str
    call.l r11
    ldi64 r11, quit_keep_stack
    call.l r11                ; ends the line; never returns
w_colon_not_compiling:
    ; Clear stale :NONAME flag and JIT peephole state
    ldi r1, 0
    ldi64 r11, var_noname_flag
    str r11, r1
    ldi64 r11, var_jit_last_type
    str r11, r1
    ; Parse the name
    ldi64 r11, parse_word
    call.l r11
    ; R9=word addr, R12=word length
    cmpi r12, 0
    lbreq w_colon_err          ; no name given
    ldi64 r0, 128
    cmp r12, r0
    lbrcs w_name_too_long      ; bit 7 is IMMEDIATE, not name length

    ; Reserve the complete header before publishing its first byte.  The body
    ; has no known total size; every subsequent compiler emitter preflights
    ; its own exact span.
    ldi64 r11, var_here
    ldn r0, r11
    mov r7, r12
    addi r7, 9                 ; link + flags/length + name
    ldi64 r11, dict_preflight
    call.l r11

    ; Save name addr/len on data stack temporarily
    subi r14, 8
    str r14, r9               ; name addr
    subi r14, 8
    str r14, r12              ; name len

    ; Write link field: current LATEST at HERE
    ldi64 r11, var_here
    ldn r0, r11               ; R0 = HERE (start of new entry)

    ; Save entry start for later (to set LATEST)
    subi r14, 8
    str r14, r0               ; entry addr on stack

    ldi64 r11, var_latest
    ldn r1, r11               ; R1 = current LATEST
    str r0, r1                ; store link
    addi r0, 8                ; skip link

    ; Write flags+len byte
    ldn r12, r14              ; peek entry addr (ignore — we need name len)
    ; Actually name len is at DSP+8
    mov r11, r14
    addi r11, 8
    ldn r12, r11              ; name len
    st.b r0, r12
    inc r0

    ; Copy name bytes
    mov r11, r14
    addi r11, 16
    ldn r9, r11               ; name addr
    ldi r1, 0
w_colon_copy:
    cmp r1, r12
    breq w_colon_name_done
    mov r7, r9
    add r7, r1
    ld.b r7, r7
    st.b r0, r7
    inc r0
    inc r1
    br w_colon_copy

w_colon_name_done:
    ; Update HERE to after the header (code starts here)
    ldi64 r11, var_here
    str r11, r0

    ; Keep the entry for ; to publish, and for RECURSE
    ldn r0, r14               ; entry addr
    ldi64 r11, var_def_entry
    str r11, r0

    ; Drop temps from data stack (entry addr, name len, name addr)
    addi r14, 24

    ; Save code-start address for ; to use if needed
    ; (not strictly needed for subroutine threading — code just follows)

    ; STATE = 1 (compiling)
    ldi r1, 1
    ldi64 r11, var_state
    str r11, r1
    ldi64 r11, var_compile_active
    str r11, r1
    ret.l

w_colon_err:
    ldi64 r10, str_no_name
    ldi64 r11, print_str
    call.l r11
    ret.l

w_name_too_long:
    ldi64 r10, str_name_too_long
    ldi64 r11, print_str
    call.l r11
    ret.l

; =====================================================================
;  ; (semicolon, IMMEDIATE) — end definition
; =====================================================================
w_semicolon:
    ; Guard: must be compiling
    ldi64 r11, var_state
    ldn r11, r11
    cmpi r11, 0
    brne w_semi_state_ok
    ldi64 r10, str_compile_only
    ldi64 r11, print_str
    call.l r11
    ldi64 r11, quit_keep_stack
    call.l r11                ; ends the line; never returns
w_semi_state_ok:
    ; Guard: must not be inside [: ... ;] quotation
    ldi64 r11, var_quot_depth
    ldn r11, r11
    cmpi r11, 0
    breq w_semi_quot_ok
    ldi64 r10, str_semi_in_quot
    ldi64 r11, print_str
    call.l r11
    ldi64 r11, quit_keep_stack
    call.l r11                ; ends the line; never returns
w_semi_quot_ok:
    ; Compile ret.l
    ldi64 r11, compile_ret
    call.l r11
    ; STATE = 0 (interpreting)
    ldi r1, 0
    ldi64 r11, var_state
    str r11, r1
    ldi64 r11, var_compile_active
    str r11, r1
    ; Reset JIT peephole state so the next definition starts clean.
    ldi64 r11, var_jit_last_type
    str r11, r1
    ; NOTE: var_noname_flag is NOT cleared here.  It persists so that
    ; IMMEDIATE (which follows ;) can detect the :NONAME case and
    ; error out.  The flag is cleared at the start of : and :NONAME.
    ; Publish the definition : began (none for :NONAME).  Its link is
    ; set again to LATEST now, which holds any word made while it compiled.
    ldi64 r11, var_def_entry
    ldn r0, r11
    cmpi r0, 0
    lbreq w_semi_done
    str r11, r1                ; R1 = 0: nothing pending any more
    ldi64 r11, var_latest
    ldn r1, r11
    str r0, r1                 ; link
    ldi64 r11, dict_publication_begin
    call.l r11
    ldi64 r11, var_latest
    str r11, r0
    ; ---- DFIND cache: seed new entry (R0 → R1) ----
    mov r1, r0
    ldi64 r11, dict_cache_seed
    call.l r11
    ldi64 r11, dict_index_notify
    call.l r11
w_semi_done:
    ret.l

; =====================================================================
;  :NONAME ( -- xt ) — begin anonymous (headerless) definition
; =====================================================================
;  Like : but no dictionary header is built. Pushes HERE (= the XT)
;  onto the data stack.  Terminated by ; which leaves the XT.
w_colonnoname:
    ; Guard: reject if already compiling
    ldi64 r11, var_state
    ldn r11, r11
    cmpi r11, 0
    breq w_colonnoname_ok
    ldi64 r10, str_nested_def
    ldi64 r11, print_str
    call.l r11
    ldi64 r11, quit_keep_stack
    call.l r11                ; ends the line; never returns
w_colonnoname_ok:
    ; Reset JIT peephole state for new definition; no named entry pending
    ldi r1, 0
    ldi64 r11, var_jit_last_type
    str r11, r1
    ldi64 r11, var_def_entry
    str r11, r1
    ; Push HERE onto data stack — this is the resulting XT
    ldi64 r11, var_here
    ldn r0, r11
    subi r14, 8
    str r14, r0
    ; Save XT for RECURSE
    ldi64 r11, var_noname_xt
    str r11, r0
    ; Set STATE = 1 (compiling)
    ldi r1, 1
    ldi64 r11, var_state
    str r11, r1
    ldi64 r11, var_compile_active
    str r11, r1
    ; Set noname flag
    ldi64 r11, var_noname_flag
    str r11, r1
    ret.l

; =====================================================================
;  Branch range check — shared by all control-flow words
; =====================================================================
; check_branch16 — abort if R1 (signed 64-bit offset) doesn't fit
;   in a signed 16-bit field (−32768 .. +32767).
;   Clobbers R11 only; saves/restores R0 on return stack.
;   MUST NOT touch R3 (PC via PSEL), R8 (UART base),
;   R9, R13 (used by some callers).
check_branch16:
    ; Check R1 >= -32768 AND R1 <= 32767.
    ; Add 0x8000 and check < 0x10000.
    ; Clobbers R11 only.  Saves/restores R0 on return stack.
    ; MUST NOT touch R3 (= PC via PSEL), R8 (UART base),
    ;   R9, R13 (used by some callers), or R15 other than push/pop.
    subi r15, 8
    str r15, r0               ; save R0
    mov r0, r1
    ldi64 r11, 32768
    add r0, r11               ; r0 = offset + 32768
    ldi64 r11, 65536
    cmp r0, r11
    brcc check_branch16_ok    ; C=0: r0 < 65536 → in range
    ; OUT OF RANGE — restore R0, then abort
    ldn r0, r15
    addi r15, 8
    ldi64 r10, str_branch_overflow
    ldi64 r11, print_str
    call.l r11
    ldi64 r11, w_abort
    call.l r11
    ; unreachable
check_branch16_ok:
    ldn r0, r15
    addi r15, 8
check_branch16_done:
    ret.l                     ; in range — return normally

; =====================================================================
;  Control Flow (all IMMEDIATE)
; =====================================================================

; IF ( flag -- )  compile: pop, test, forward branch if zero
;   Emits: ldn r1, r14; addi r14, 8; cmpi r1, 0; lbreq <placeholder>
;   Pushes fixup address onto data stack
w_if:
    ; --- Interpret-mode IF support ---
    ; If STATE=0 (interpret), start a temporary compilation block.
    ; If already in temp-compile (depth>0), just increment depth.
    ldi64 r11, var_interp_if_depth
    ldn r0, r11
    cmpi r0, 0
    brne w_if_bump_depth       ; depth>0 → nested IF in temp block

    ; depth==0 — check STATE
    ldi64 r11, var_state
    ldn r11, r11
    cmpi r11, 0
    brne w_if_compile          ; STATE=1 → normal colon def, compile

    ; STATE=0, depth=0 → interpret-mode IF.  Start temp compilation.
    ; Save HERE as entry point
    ldi64 r11, var_here
    ldn r0, r11
    ldi64 r11, var_interp_if_start
    str r11, r0
    ; Set depth = 1
    ldi r0, 1
    ldi64 r11, var_interp_if_depth
    str r11, r0
    ; Switch to compile mode
    ldi r0, 1
    ldi64 r11, var_state
    str r11, r0
    lbr w_if_compile

w_if_bump_depth:
    ; Already in temp-compile block, nested IF — increment depth
    addi r0, 1
    ldi64 r11, var_interp_if_depth
    str r11, r0
    ; Fall through to compile IF code

w_if_compile:
    ; --- Original IF compilation ---
    ; Compile: ldn r1, r14 (0x50, 0x1E)
    ldi r1, 0x50
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x1E
    ldi64 r11, compile_byte
    call.l r11
    ; addi r14, 8 = 0x62 0xE0 0x08
    ldi r1, 0x62
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0xE0
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x08
    ldi64 r11, compile_byte
    call.l r11
    ; cmpi r1, 0 = 0x66 0x10 0x00
    ldi r1, 0x66
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x10
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x00
    ldi64 r11, compile_byte
    call.l r11
    ; lbreq <placeholder> → 0x41 0xXX 0xXX (LBREQ = LBR family, cond=EQ=1)
    ; LBR family: F=4, N=cond. EQ=1 → byte0 = 0x41
    ; Then 16-bit signed offset (LE)
    ; Push current HERE (= address of the offset bytes) for fixup
    ldi64 r11, var_here
    ldn r1, r11
    ; Compile the branch opcode
    mov r0, r1
    ldi r7, 3
    ldi64 r11, dict_preflight
    call.l r11
    ldi r7, 0x41
    st.b r0, r7
    inc r0
    ; Push fixup address (where offset bytes go)
    subi r14, 8
    str r14, r0
    ; Write placeholder offset (0x0000)
    ldi r7, 0
    st.b r0, r7
    inc r0
    st.b r0, r7
    inc r0
    ; Update HERE
    ldi64 r11, var_here
    str r11, r0
    ret.l

; ELSE (IMMEDIATE) — resolve IF forward branch, start new forward branch
w_else:
    ; First compile an unconditional forward branch (lbr <placeholder>)
    ; LBR unconditional: F=4, N=0 → 0x40
    ldi64 r11, var_here
    ldn r0, r11
    ldi r7, 3
    ldi64 r11, dict_preflight
    call.l r11
    ldi r7, 0x40
    st.b r0, r7
    inc r0
    ; Save new fixup address
    mov r13, r0               ; save else-fixup addr
    ; Placeholder
    ldi r7, 0
    st.b r0, r7
    inc r0
    st.b r0, r7
    inc r0
    ; Update HERE
    ldi64 r11, var_here
    str r11, r0

    ; Now resolve the IF fixup: pop IF's fixup addr, patch it
    ; fixup_addr = opcode+1 (where offset bytes start)
    ; offset = target - (fixup_addr + 2) = target - (opcode + 3)
    ldn r9, r14               ; IF's fixup address
    addi r14, 8               ; pop
    ldi64 r11, var_here
    ldn r0, r11               ; current HERE = target
    mov r1, r0
    sub r1, r9                ; r1 = target - fixup_addr
    subi r1, 2                ; r1 = target - (fixup_addr + 2)
    ; Range check
    ldi64 r11, check_branch16
    call.l r11
    ; Patch the 16-bit offset (big-endian: high byte first)
    mov r7, r1
    lsri r7, 8
    st.b r9, r7               ; high byte at fixup_addr
    inc r9
    st.b r9, r1               ; low byte at fixup_addr+1

    ; Push the ELSE fixup address
    subi r14, 8
    str r14, r13
    ret.l

; THEN (IMMEDIATE) — resolve forward branch from IF or ELSE
w_then:
    ; Pop fixup address (= opcode+1, where offset bytes start)
    ldn r9, r14
    addi r14, 8
    ; offset = target - (fixup_addr + 2)
    ldi64 r11, var_here
    ldn r0, r11               ; target = HERE
    mov r1, r0
    sub r1, r9                ; r1 = target - fixup_addr
    subi r1, 2                ; r1 = target - (fixup_addr + 2)
    ; Range check
    ldi64 r11, check_branch16
    call.l r11
    ; Patch 16-bit big-endian offset
    mov r7, r1
    lsri r7, 8
    st.b r9, r7               ; high byte at fixup_addr
    inc r9
    st.b r9, r1               ; low byte at fixup_addr+1

    ; --- Interpret-mode IF: check if this closes a temp block ---
    ldi64 r11, var_interp_if_depth
    ldn r0, r11
    cmpi r0, 0
    breq w_then_done           ; not in temp mode
    subi r0, 1
    str r11, r0               ; decrement depth
    cmpi r0, 0
    brne w_then_done           ; still nested, not outermost

    ; Outermost THEN — compile ret, execute temp code, restore HERE
    ldi64 r11, compile_ret
    call.l r11
    ; Switch back to interpret mode
    ldi r0, 0
    ldi64 r11, var_state
    str r11, r0
    ; Execute the temporary code
    ldi64 r11, var_interp_if_start
    ldn r9, r11
    call.l r9
    ; Clear temp code memory to prevent residual data issues.
    ; Without this, ALLOT'd memory past HERE retains compiled
    ; temp bytes, causing spurious mismatches in COMPARE etc.
    ldi64 r11, var_here
    ldn r1, r11               ; r1 = current HERE (end of temp code)
    ldi64 r11, var_interp_if_start
    ldn r0, r11               ; r0 = start of temp code
w_then_clear:
    cmp r0, r1
    breq w_then_clear_done
    ldi r7, 0
    st.b r0, r7
    inc r0
    br w_then_clear
w_then_clear_done:
    ; Restore HERE to discard temp code
    ldi64 r11, var_interp_if_start
    ldn r0, r11
    ldi64 r11, var_here
    str r11, r0

w_then_done:
    ret.l

; BEGIN (IMMEDIATE) — push current HERE as loop target
w_begin:
    ldi64 r11, var_here
    ldn r1, r11
    subi r14, 8
    str r14, r1
    ret.l

; UNTIL (IMMEDIATE) — compile: pop, test, branch back if zero
;   Emits: ldn r1, r14; addi r14, 8; cmpi r1, 0; lbreq <back>
w_until:
    ; Compile: ldn r1, r14 (0x50, 0x1E)
    ldi r1, 0x50
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x1E
    ldi64 r11, compile_byte
    call.l r11
    ; addi r14, 8 = 0x62 0xE0 0x08
    ldi r1, 0x62
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0xE0
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x08
    ldi64 r11, compile_byte
    call.l r11
    ; cmpi r1, 0 = 0x66 0x10 0x00
    ldi r1, 0x66
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x10
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x00
    ldi64 r11, compile_byte
    call.l r11
    ; lbreq <back> — offset = target - (opcode_addr + 3)
    ldn r9, r14               ; BEGIN target addr
    addi r14, 8
    ldi64 r11, var_here
    ldn r0, r11               ; current HERE = position of lbreq opcode
    ; offset = target - (HERE + 3)   (PC is at HERE+3 after consuming 3-byte LBR)
    mov r1, r9
    sub r1, r0
    subi r1, 3                ; offset = target - (HERE + 3)
    ; Range check
    ldi64 r11, check_branch16
    call.l r11
    ; Compile lbreq (0x41) + 16-bit big-endian offset
    ldi r7, 3
    ldi64 r11, dict_preflight
    call.l r11
    ldi r7, 0x41
    st.b r0, r7
    inc r0
    ; Write big-endian: high byte first, then low byte
    mov r7, r1
    lsri r7, 8
    st.b r0, r7               ; high byte
    inc r0
    st.b r0, r1               ; low byte
    inc r0
    ; Update HERE
    ldi64 r11, var_here
    str r11, r0
    ret.l

; WHILE (IMMEDIATE) — like IF but inside BEGIN..WHILE..REPEAT
;   Compiles conditional forward branch, pushes fixup addr
;   Stack: ( begin-addr -- begin-addr fixup-addr )
w_while:
    ; Same as IF — compile test and forward branch
    ; Save begin-addr temporarily
    ldn r9, r14               ; begin-addr (keep on stack)
    ; Compile: ldn r1, r14
    ldi r1, 0x50
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x1E
    ldi64 r11, compile_byte
    call.l r11
    ; addi r14, 8 = 0x62 0xE0 0x08
    ldi r1, 0x62
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0xE0
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x08
    ldi64 r11, compile_byte
    call.l r11
    ; cmpi r1, 0 = 0x66 0x10 0x00
    ldi r1, 0x66
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x10
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x00
    ldi64 r11, compile_byte
    call.l r11
    ; lbreq <placeholder>
    ldi64 r11, var_here
    ldn r0, r11
    ldi r7, 3
    ldi64 r11, dict_preflight
    call.l r11
    ldi r7, 0x41
    st.b r0, r7
    inc r0
    ; Push fixup addr (ON TOP of begin-addr which is already on stack)
    subi r14, 8
    str r14, r0
    ; Placeholder
    ldi r7, 0
    st.b r0, r7
    inc r0
    st.b r0, r7
    inc r0
    ldi64 r11, var_here
    str r11, r0
    ret.l

; REPEAT (IMMEDIATE) — compile backward branch to BEGIN, resolve WHILE
;   Stack: ( begin-addr fixup-addr -- )
w_repeat:
    ; Pop WHILE fixup addr
    ldn r13, r14              ; while-fixup
    addi r14, 8
    ; Pop BEGIN addr
    ldn r9, r14               ; begin-addr
    addi r14, 8
    ; Compile unconditional backward branch: lbr <begin>
    ldi64 r11, var_here
    ldn r0, r11
    ; offset = begin-addr - (opcode_addr+3)
    mov r1, r9
    sub r1, r0
    subi r1, 3
    ; Range check (backward branch)
    ldi64 r11, check_branch16
    call.l r11
    ; Preflight the complete branch before its first byte.  Exact three-byte
    ; space is valid; a full dictionary cannot leak the opcode into XMEM.
    ldi r7, 3
    ldi64 r11, dict_preflight
    call.l r11
    ldi r7, 0x40              ; LBR unconditional
    st.b r0, r7
    inc r0
    ; store 16-bit big-endian offset
    mov r7, r1
    lsri r7, 8
    st.b r0, r7               ; high byte
    inc r0
    st.b r0, r1               ; low byte
    inc r0
    ; Update HERE
    ldi64 r11, var_here
    str r11, r0
    ; Now resolve WHILE forward branch
    ; fixup at r13, target = HERE; offset = HERE - (fixup + 2)
    ldi64 r11, var_here
    ldn r0, r11
    mov r1, r0
    sub r1, r13
    subi r1, 2                ; offset = target - (fixup_addr + 2)
    ; Range check (forward branch)
    ldi64 r11, check_branch16
    call.l r11
    ; Patch big-endian: high byte first
    mov r7, r1
    lsri r7, 8
    st.b r13, r7              ; high byte at fixup_addr
    inc r13
    st.b r13, r1              ; low byte at fixup_addr+1
    ret.l

; =====================================================================
; CASE/OF/ENDOF/ENDCASE (all IMMEDIATE) — ANS Forth CORE EXT
; =====================================================================
; Compile-time data stack usage:
;   CASE pushes 0 sentinel
;   OF compiles OVER = IF DROP, pushes forward-branch fixup
;   ENDOF resolves OF branch (like ELSE), pushes its own fixup
;   ENDCASE compiles DROP, resolves all ENDOF fixups until sentinel 0

; CASE (IMMEDIATE) — push sentinel
w_case:
    ; push 0 onto data stack as sentinel
    subi r14, 8
    ldi r1, 0
    str r14, r1
    ret.l

; OF (IMMEDIATE) — compile OVER = IF DROP
;   At runtime: ( x1 x2 -- | x1 )  if x2=x1 drop both, else skip clause
w_of:
    ; compile_call(w_over) — duplicate selector under test value
    ldi64 r1, w_over
    ldi64 r11, compile_call
    call.l r11
    ; compile_call(w_equal) — compare
    ldi64 r1, w_equal
    ldi64 r11, compile_call
    call.l r11
    ; IF: compile pop-test-branch (same as w_if)
    ;   ldn r1, r14 (0x50 0x1E)
    ldi r1, 0x50
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x1E
    ldi64 r11, compile_byte
    call.l r11
    ;   addi r14, 8 (0x62 0xE0 0x08)
    ldi r1, 0x62
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0xE0
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x08
    ldi64 r11, compile_byte
    call.l r11
    ;   cmpi r1, 0 (0x66 0x10 0x00)
    ldi r1, 0x66
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x10
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x00
    ldi64 r11, compile_byte
    call.l r11
    ;   lbreq <placeholder> (0x41 + 2 bytes offset)
    ldi64 r11, var_here
    ldn r0, r11
    ldi r7, 3
    ldi64 r11, dict_preflight
    call.l r11
    ldi r7, 0x41
    st.b r0, r7
    inc r0
    ; push fixup address
    subi r14, 8
    str r14, r0
    ; placeholder offset
    ldi r7, 0
    st.b r0, r7
    inc r0
    st.b r0, r7
    inc r0
    ; update HERE
    ldi64 r11, var_here
    str r11, r0
    ; compile_call(w_drop) — if matched, drop the selector
    ldi64 r1, w_drop
    ldi64 r11, compile_call
    call.l r11
    ret.l

; ENDOF (IMMEDIATE) — same as ELSE: compile forward jump, resolve OF branch
w_endof:
    ldi64 r11, w_else
    call.l r11
    ret.l

; ENDCASE (IMMEDIATE) — compile DROP, resolve all ENDOF fixups
w_endcase:
    ; compile_call(w_drop) — drop the selector at runtime
    ldi64 r1, w_drop
    ldi64 r11, compile_call
    call.l r11
    ; Loop: pop fixup addresses and resolve (THEN) until sentinel 0
w_endcase_loop:
    ldn r9, r14               ; peek at TOS
    cmpi r9, 0
    breq w_endcase_done       ; sentinel reached
    ; Pop and resolve (same as w_then logic)
    addi r14, 8               ; pop fixup addr into R9
    ; offset = HERE - (fixup_addr + 2)
    ldi64 r11, var_here
    ldn r0, r11               ; target = HERE
    mov r1, r0
    sub r1, r9                ; r1 = HERE - fixup_addr
    subi r1, 2                ; r1 = HERE - (fixup_addr + 2)
    ; Range check
    ldi64 r11, check_branch16
    call.l r11
    ; Patch big-endian offset
    mov r7, r1
    lsri r7, 8
    st.b r9, r7               ; high byte
    inc r9
    st.b r9, r1               ; low byte
    lbr w_endcase_loop
w_endcase_done:
    addi r14, 8               ; pop the sentinel 0
    ret.l

; DO (IMMEDIATE) — start a counted loop
;   ( limit index -- ) at runtime
;   Compiles: move limit and index to return stack
;   Pushes HERE as loop target
w_do:
    ; Guard: compile-only
    ldi64 r11, var_state
    ldn r11, r11
    cmpi r11, 0
    brne w_do_ok
    ldi64 r10, str_compile_only
    ldi64 r11, print_str
    call.l r11
    ldi64 r11, quit_keep_stack
    call.l r11                ; ends the line; never returns
w_do_ok:
    ; Compile at runtime:
    ;   ldn r1, r14       ; index (TOS)          = 50 1E
    ;   addi r14, 8                               = 62 E0 08
    ;   ldn r7, r14       ; limit (NOS)           = 50 7E
    ;   addi r14, 8                               = 62 E0 08
    ;   subi r15, 8       ; push limit to RSP     = 67 F0 08
    ;   str r15, r7                               = 54 F7
    ;   subi r15, 8       ; push index to RSP     = 67 F0 08
    ;   str r15, r1                               = 54 F1
    ldi r1, 0x50
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x1E
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x62
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0xE0
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x08
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x50
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x7E
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x62
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0xE0
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x08
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x67
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0xF0
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x08
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x54
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0xF7
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x67
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0xF0
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x08
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x54
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0xF1
    ldi64 r11, compile_byte
    call.l r11
    ; Push loop-target = HERE
    ldi64 r11, var_here
    ldn r1, r11
    subi r14, 8
    str r14, r1
    ; Save the parent scope's fixup base on the data stack, then start this
    ; loop's suffix at the current top of the shared fixup stack.
    ldi64 r11, var_leave_base
    ldn r1, r11
    subi r14, 8
    str r14, r1               ; push saved parent base
    ldi64 r11, var_leave_count
    ldn r1, r11
    ldi64 r11, var_leave_base
    str r11, r1               ; current base = current stack top
    ret.l

; ?DO (IMMEDIATE) — start a counted loop, skip body if limit == index
;   ( limit index -- ) at runtime
;   Same as DO but compiles a forward branch when limit == index.
;   Uses LEAVE fixup mechanism so LOOP resolves the skip.
w_qdo:
    ; Guard: compile-only
    ldi64 r11, var_state
    ldn r11, r11
    cmpi r11, 0
    brne w_qdo_ok
    ldi64 r10, str_compile_only
    ldi64 r11, print_str
    call.l r11
    ldi64 r11, quit_keep_stack
    call.l r11                ; ends the line; never returns
w_qdo_ok:
    ; Compile the DO preamble: pop limit & index, push to RSP
    ;   ldn r1, r14       ; index (TOS)          = 50 1E
    ;   addi r14, 8                               = 62 E0 08
    ;   ldn r7, r14       ; limit (NOS)           = 50 7E
    ;   addi r14, 8                               = 62 E0 08
    ;   subi r15, 8       ; push limit to RSP     = 67 F0 08
    ;   str r15, r7                               = 54 F7
    ;   subi r15, 8       ; push index to RSP     = 67 F0 08
    ;   str r15, r1                               = 54 F1
    ldi r1, 0x50
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x1E
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x62
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0xE0
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x08
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x50
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x7E
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x62
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0xE0
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x08
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x67
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0xF0
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x08
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x54
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0xF7
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x67
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0xF0
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x08
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x54
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0xF1
    ldi64 r11, compile_byte
    call.l r11
    ; --- ?DO skip check ---
    ; At runtime r1=index, r7=limit (still in regs from preamble above).
    ; Compile:
    ;   cmp r1, r7        ; 77 17
    ;   lbrne +6          ; 42 00 06  (skip unloop+lbr if NOT equal)
    ;   addi r15, 16      ; 62 F0 10  (unloop)
    ;   lbr <fixup>       ; 40 XX XX  (forward jump, LEAVE-style)
    ; cmp r1, r7 = 77 17
    ldi r1, 0x77
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x17
    ldi64 r11, compile_byte
    call.l r11
    ; lbrne +6 = 42 00 06
    ldi r1, 0x42
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x00
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x06
    ldi64 r11, compile_byte
    call.l r11
    ; addi r15, 16 = 62 F0 10  (unloop)
    ldi r1, 0x62
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0xF0
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x10
    ldi64 r11, compile_byte
    call.l r11
    ; lbr <placeholder> = 40 XX XX
    ldi r1, 0x40
    ldi64 r11, compile_byte
    call.l r11
    ; Record fixup address (HERE = first offset byte)
    ldi64 r11, var_here
    ldn r13, r11              ; R13 = fixup addr
    ; Placeholder offset bytes
    ldi r1, 0x00
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x00
    ldi64 r11, compile_byte
    call.l r11
    ; --- Now push loop-target = HERE (after the skip check) ---
    ldi64 r11, var_here
    ldn r1, r11
    subi r14, 8
    str r14, r1
    ; Save the parent scope's fixup base and start this loop's suffix at the
    ; current top of the shared fixup stack.
    ldi64 r11, var_leave_base
    ldn r1, r11
    subi r14, 8
    str r14, r1               ; push saved parent base
    ldi64 r11, var_leave_count
    ldn r1, r11
    ldi64 r11, var_leave_base
    str r11, r1               ; current base = current stack top
    ; The implicit zero-trip branch is the first LEAVE-style fixup owned by
    ; this loop.  Append it instead of overwriting an outer loop's slot.
    cmpi r1, 128
    brcc w_qdo_fixup_ok
    ldi64 r10, str_leave_overflow
    ldi64 r11, print_str
    call.l r11
    ldi64 r11, w_abort
    call.l r11
w_qdo_fixup_ok:
    mov r9, r1
    lsli r9, 3
    ldi64 r7, var_leave_fixups
    add r7, r9
    str r7, r13               ; fixups[count] = skip fixup addr
    ldi64 r11, var_leave_count
    inc r1
    str r11, r1               ; advance shared fixup-stack top
w_qdo_done:
    ret.l

; LOOP (IMMEDIATE) — end counted loop
;   Compiles: increment index on RSP, compare to limit, branch back if not done
;   Then: clean up RSP (drop limit & index)
w_loop:
    ; Guard: compile-only
    ldi64 r11, var_state
    ldn r11, r11
    cmpi r11, 0
    brne w_loop_ok
    ldi64 r10, str_compile_only
    ldi64 r11, print_str
    call.l r11
    ldi64 r11, quit_keep_stack
    call.l r11                ; ends the line; never returns
w_loop_ok:
    ; Compile at runtime:
    ;   ldn r1, r15       ; index from RSP
    ;   addi r1, 1        ; increment (INC would also work but let's use ADDI for clarity)
    ;   str r15, r1       ; store back
    ;   mov r7, r15       ; copy RSP
    ;   addi r7, 8        ; point to limit
    ;   ldn r7, r7        ; load limit
    ;   cmp r1, r7        ; index vs limit
    ;   lbrne <loop-top>  ; branch if not equal
    ;   addi r15, 16      ; drop both from RSP
    ; Encoded:
    ;   ldn r1, r15  = 50 1F
    ;   inc r1       = 11
    ;   str r15, r1  = 54 F1
    ;   mov r7, r15  = 78 7F    (ALU MOV = sub 8)
    ;   addi r7, 8   = 62 70 08
    ;   ldn r7, r7   = 50 77
    ;   cmp r1, r7   = 77 17    (ALU CMP = sub 7)
    ;   lbrne <off>  = 42 XX XX
    ;   addi r15, 16 = 62 F0 10

    ; ldn r1, r15
    ldi r1, 0x50
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x1F
    ldi64 r11, compile_byte
    call.l r11
    ; inc r1 = 0x11
    ldi r1, 0x11
    ldi64 r11, compile_byte
    call.l r11
    ; str r15, r1 = 54 F1
    ldi r1, 0x54
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0xF1
    ldi64 r11, compile_byte
    call.l r11
    ; mov r7, r15 = 78 7F
    ldi r1, 0x78
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x7F
    ldi64 r11, compile_byte
    call.l r11
    ; addi r7, 8 = 62 70 08
    ldi r1, 0x62
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x70
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x08
    ldi64 r11, compile_byte
    call.l r11
    ; ldn r7, r7 = 50 77
    ldi r1, 0x50
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x77
    ldi64 r11, compile_byte
    call.l r11
    ; cmp r1, r7 = 77 17
    ldi r1, 0x77
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x17
    ldi64 r11, compile_byte
    call.l r11
    ; lbrne <loop-top>
    ; Pop the parent scope's fixup base (pushed by DO after loop-target).
    ldn r12, r14              ; saved parent base
    addi r14, 8
    ; Pop loop-target
    ldn r9, r14               ; loop target addr
    addi r14, 8
    ldi64 r11, var_here
    ldn r0, r11
    ldi r7, 6                 ; branch + loop-frame cleanup
    ldi64 r11, dict_preflight
    call.l r11
    ldi r7, 0x42              ; LBRNE
    st.b r0, r7
    inc r0
    ; offset = target - (opcode_addr+3); R0 is at opcode+1
    mov r1, r9
    sub r1, r0
    subi r1, 2                ; offset = target - (R0 + 2) = target - (opcode+3)
    ; Range check (backward branch to loop-top)
    ldi64 r11, check_branch16
    call.l r11
    ; Write big-endian: high byte first, then low byte
    mov r7, r1
    lsri r7, 8
    st.b r0, r7               ; high byte
    inc r0
    st.b r0, r1               ; low byte
    inc r0
    ; addi r15, 16 = 62 F0 10
    ldi r7, 0x62
    st.b r0, r7
    inc r0
    ldi r7, 0xF0
    st.b r0, r7
    inc r0
    ldi r7, 0x10
    st.b r0, r7
    inc r0
    ; Update HERE
    ldi64 r11, var_here
    str r11, r0
    ; --- Resolve LEAVE fixups ---
    ; R0 = HERE (target for LEAVE branches = just past LOOP cleanup)
    ; R12 = saved parent base (from DO)
    ; Patch only this loop's suffix [leave_base, leave_count).  Outer-loop
    ; fixups remain untouched until their own LOOP closes the scope.
    ldi64 r11, var_leave_count
    ldn r1, r11               ; current leave_count
    ldi64 r11, var_leave_base
    ldn r7, r11               ; first fixup owned by this loop
    cmp r7, r1
    breq w_loop_leave_done
    ldi64 r9, var_leave_fixups
w_loop_leave_resolve:
    cmp r7, r1
    breq w_loop_leave_done
    ; fixup_addr = var_leave_fixups[r7]
    mov r11, r7
    lsli r11, 3               ; index * 8
    add r11, r9               ; &var_leave_fixups[index]
    ldn r11, r11              ; fixup_addr
    ; offset = HERE - (fixup_addr + 2)
    mov r13, r0
    sub r13, r11
    subi r13, 2
    ; Patch big-endian: high byte then low byte
    mov r1, r13               ; preserve full offset for low byte
    lsri r1, 8
    st.b r11, r1              ; high byte at fixup_addr
    inc r11
    st.b r11, r13             ; low byte at fixup_addr+1
    inc r7
    ldi64 r11, var_leave_count
    ldn r1, r11               ; reload count (R1 was clobbered)
    br w_loop_leave_resolve
w_loop_leave_done:
    ; Pop this loop's suffix, then restore the parent scope's base.
    ldi64 r11, var_leave_base
    ldn r1, r11
    ldi64 r11, var_leave_count
    str r11, r1
    ldi64 r11, var_leave_base
    str r11, r12
    ret.l

; I (IMMEDIATE at compile time but not actually — it's a runtime word)
; I ( -- index ) push loop index from RSP
;   When called via compiled trampoline, RSP has:
;   [ret_from_trampoline, ret_from_compiled_call, index, limit, ...]
;   So index is at RSP+16
w_i:
    mov r11, r15
    addi r11, 16              ; skip two return addresses
    ldn r1, r11               ; index
    subi r14, 8
    str r14, r1
    ret.l

; =====================================================================
;  BIOS v0.5 / v1.0 — New Words
; =====================================================================

; EXIT (IMMEDIATE) — compile ret.l inline (same as what ; does)
w_exit:
    ldi64 r11, compile_ret
    call.l r11
    ret.l

; >R (IMMEDIATE) — compile inline: pop data stack, push return stack
;   Emits:  ldn r1, r14  (50 1E)
;           addi r14, 8  (62 E0 08)
;           subi r15, 8  (67 F0 08)
;           str r15, r1  (54 F1)
;   Total = 10 bytes
w_to_r:
    ldi r1, 0x50
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x1E
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x62
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0xE0
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x08
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x67
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0xF0
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x08
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x54
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0xF1
    ldi64 r11, compile_byte
    call.l r11
    ret.l

; R> (IMMEDIATE) — compile inline: pop return stack, push data stack
;   Increment R15 before reading the old slot so popping at RS_TOP raises
;   IVEC_STACK_FAULT (-6) before accessing unmapped memory at Bank 0's end.
;   Emits:  mov r11, r15 (78 BF)
;           addi r15, 8  (62 F0 08)
;           ldn r1, r11  (50 1B)
;           subi r14, 8  (67 E0 08)
;           str r14, r1  (54 E1)
;   Total = 12 bytes
w_r_from:
    ldi r1, 0x78
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0xBF
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x62
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0xF0
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x08
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x50
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x1B
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x67
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0xE0
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x08
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x54
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0xE1
    ldi64 r11, compile_byte
    call.l r11
    ret.l

; R@ (IMMEDIATE) — compile inline: peek return stack, push data stack
;   Emits:  ldn r1, r15  (50 1F)
;           subi r14, 8  (67 E0 08)
;           str r14, r1  (54 E1)
;   Total = 7 bytes
w_r_fetch:
    ldi r1, 0x50
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x1F
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x67
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0xE0
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x08
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x54
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0xE1
    ldi64 r11, compile_byte
    call.l r11
    ret.l

; J ( -- outer-index ) outer loop index via trampoline
;   RSP layout when called from nested DO..LOOP via trampoline:
;   RSP+0   return to trampoline ret.l
;   RSP+8   return to compiled code
;   RSP+16  inner loop index
;   RSP+24  inner loop limit
;   RSP+32  outer loop index ← this
w_j:
    mov r11, r15
    addi r11, 16              ; skip two return addresses
    addi r11, 16              ; skip inner loop index + limit
    ldn r1, r11
    subi r14, 8
    str r14, r1
    ret.l

; UNLOOP (IMMEDIATE) — compile: drop loop index+limit from RSP
;   Emits: addi r15, 16  (62 F0 10)
;   Total = 3 bytes
w_unloop:
    ; Guard: compile-only
    ldi64 r11, var_state
    ldn r11, r11
    cmpi r11, 0
    brne w_unloop_ok
    ldi64 r10, str_compile_only
    ldi64 r11, print_str
    call.l r11
    ldi64 r11, quit_keep_stack
    call.l r11                ; ends the line; never returns
w_unloop_ok:
    ldi r1, 0x62
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0xF0
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x10
    ldi64 r11, compile_byte
    call.l r11
    ret.l

; +LOOP (IMMEDIATE) — end counted loop with custom increment
;   Like LOOP but adds TOS to index instead of 1
;   Compiles:
;     ldn r7, r14       ; increment from data stack     50 7E
;     addi r14, 8       ;                               62 E0 08
;     ldn r1, r15       ; index from RSP                50 1F
;     add r1, r7        ; add increment                 70 17
;     str r15, r1       ; store back                    54 F1
;     mov r7, r15       ; copy RSP                      78 7F
;     addi r7, 8        ; point to limit                62 70 08
;     ldn r7, r7        ; load limit                    50 77
;     cmp r1, r7        ; index vs limit                77 17
;     lbrne <loop-top>  ; branch if not equal           42 XX XX
;     addi r15, 16      ; drop both from RSP            62 F0 10
w_plus_loop:
    ; Guard: compile-only
    ldi64 r11, var_state
    ldn r11, r11
    cmpi r11, 0
    brne w_plus_loop_ok
    ldi64 r10, str_compile_only
    ldi64 r11, print_str
    call.l r11
    ldi64 r11, quit_keep_stack
    call.l r11                ; ends the line; never returns
w_plus_loop_ok:
    ; ldn r7, r14 = 50 7E
    ldi r1, 0x50
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x7E
    ldi64 r11, compile_byte
    call.l r11
    ; addi r14, 8 = 62 E0 08
    ldi r1, 0x62
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0xE0
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x08
    ldi64 r11, compile_byte
    call.l r11
    ; ldn r1, r15 = 50 1F
    ldi r1, 0x50
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x1F
    ldi64 r11, compile_byte
    call.l r11
    ; add r1, r7 = 70 17
    ldi r1, 0x70
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x17
    ldi64 r11, compile_byte
    call.l r11
    ; str r15, r1 = 54 F1
    ldi r1, 0x54
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0xF1
    ldi64 r11, compile_byte
    call.l r11
    ; mov r7, r15 = 78 7F
    ldi r1, 0x78
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x7F
    ldi64 r11, compile_byte
    call.l r11
    ; addi r7, 8 = 62 70 08
    ldi r1, 0x62
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x70
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x08
    ldi64 r11, compile_byte
    call.l r11
    ; ldn r7, r7 = 50 77
    ldi r1, 0x50
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x77
    ldi64 r11, compile_byte
    call.l r11
    ; cmp r1, r7 = 77 17
    ldi r1, 0x77
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x17
    ldi64 r11, compile_byte
    call.l r11
    ; lbrne <loop-top>: 42 XX XX
    ; Pop the parent scope's fixup base (pushed by DO after loop-target).
    ldn r12, r14              ; saved parent base
    addi r14, 8
    ; Pop loop-target
    ldn r9, r14               ; loop target addr from data stack
    addi r14, 8
    ldi64 r11, var_here
    ldn r0, r11
    ldi r7, 6                 ; branch + loop-frame cleanup
    ldi64 r11, dict_preflight
    call.l r11
    ldi r7, 0x42              ; LBRNE
    st.b r0, r7
    inc r0
    mov r1, r9
    sub r1, r0
    subi r1, 2                ; offset = target - (opcode_addr+3)
    ; Range check (backward branch to loop-top)
    ldi64 r11, check_branch16
    call.l r11
    mov r7, r1
    lsri r7, 8
    st.b r0, r7               ; high byte
    inc r0
    st.b r0, r1               ; low byte
    inc r0
    ; addi r15, 16 = 62 F0 10
    ldi r7, 0x62
    st.b r0, r7
    inc r0
    ldi r7, 0xF0
    st.b r0, r7
    inc r0
    ldi r7, 0x10
    st.b r0, r7
    inc r0
    ldi64 r11, var_here
    str r11, r0
    ; --- Resolve only this loop's LEAVE-fixup suffix (same as w_loop) ---
    ldi64 r11, var_leave_count
    ldn r1, r11
    ldi64 r11, var_leave_base
    ldn r7, r11
    cmp r7, r1
    breq w_ploop_leave_done
    ldi64 r9, var_leave_fixups
w_ploop_leave_resolve:
    cmp r7, r1
    breq w_ploop_leave_done
    mov r11, r7
    lsli r11, 3
    add r11, r9
    ldn r11, r11              ; fixup_addr
    mov r13, r0
    sub r13, r11
    subi r13, 2
    mov r1, r13
    lsri r1, 8
    st.b r11, r1
    inc r11
    st.b r11, r13
    inc r7
    ldi64 r11, var_leave_count
    ldn r1, r11
    br w_ploop_leave_resolve
w_ploop_leave_done:
    ldi64 r11, var_leave_base
    ldn r1, r11
    ldi64 r11, var_leave_count
    str r11, r1
    ldi64 r11, var_leave_base
    str r11, r12
    ret.l

; AGAIN (IMMEDIATE) — unconditional backward branch
;   Pops loop target from stack, compiles lbr <offset>
w_again:
    ldn r9, r14               ; target from stack
    addi r14, 8
    ldi64 r11, var_here
    ldn r0, r11
    ldi r7, 3
    ldi64 r11, dict_preflight
    call.l r11
    ldi r7, 0x40              ; LBR (unconditional)
    st.b r0, r7
    inc r0
    mov r1, r9
    sub r1, r0
    subi r1, 2                ; offset = target - (lbr_addr + 3)
    ; Range check
    ldi64 r11, check_branch16
    call.l r11
    mov r7, r1
    lsri r7, 8
    st.b r0, r7               ; high byte
    inc r0
    st.b r0, r1               ; low byte
    inc r0
    ldi64 r11, var_here
    str r11, r0
    ret.l

; STATE ( -- addr ) push address of var_state
w_state:
    ldi64 r1, var_state
    subi r14, 8
    str r14, r1
    ret.l

; [ (IMMEDIATE) — switch to interpret mode
w_left_bracket:
    ldi r1, 0
    ldi64 r11, var_state
    str r11, r1
    ret.l

; ] — switch to compile mode
w_right_bracket:
    ldi r1, 1
    ldi64 r11, var_state
    str r11, r1
    ret.l

; LITERAL (IMMEDIATE) — compile literal from TOS
;   Takes value from data stack, emits jit_compile_literal (compact
;   when 0–255, sets peephole state so the next word can fold).
w_literal:
    ldn r1, r14               ; pop value
    addi r14, 8
    ldi64 r11, jit_compile_literal
    call.l r11
    ret.l

; IMMEDIATE — set IMMEDIATE flag on most recent word
w_immediate:
    ; Guard: reject if last definition was :NONAME
    ldi64 r11, var_noname_flag
    ldn r11, r11
    cmpi r11, 0
    breq w_immediate_ok
    ldi64 r10, str_imm_noname
    ldi64 r11, print_str
    call.l r11
    ldi64 r11, quit_keep_stack
    call.l r11                ; ends the line; never returns
w_immediate_ok:
    ldi64 r11, var_latest
    ldn r9, r11               ; R9 = latest entry address
    mov r11, r9
    addi r11, 8               ; point to flags+len byte
    ld.b r0, r11              ; read it
    ori r0, 0x80              ; set IMMEDIATE bit
    st.b r11, r0              ; write back
    ret.l

; CREATE ( "name" -- ) — create dictionary entry, runtime pushes data-field addr
;   Like VARIABLE but doesn't allot a cell; leaves HERE at the data field.
w_create:
    ; Parse name
    ldi64 r11, parse_word
    call.l r11
    cmpi r12, 0
    lbreq w_create_err
    ldi64 r0, 128
    cmp r12, r0
    lbrcs w_name_too_long

    ; Save name info
    mov r13, r9               ; R13 = name addr
    mov r7, r12               ; R7 = name len

    ; Build dictionary entry header at HERE
    ldi64 r11, var_here
    ldn r0, r11               ; R0 = HERE
    mov r7, r12
    addi r7, 39                ; header (9+name) + 30-byte trampoline
    ldi64 r11, dict_preflight
    call.l r11
    mov r7, r12                ; restore name length
    mov r1, r0                ; save entry start in R1

    ; Link field = current LATEST
    ldi64 r11, var_latest
    ldn r11, r11
    str r0, r11               ; write link
    addi r0, 8

    ; Flags+len byte (just length, no IMMEDIATE)
    st.b r0, r7
    inc r0

    ; Copy name
    mov r11, r13              ; R11 = source name
    mov r12, r7               ; R12 = count
w_create_copy:
    ld.b r9, r11
    st.b r0, r9
    inc r11
    inc r0
    dec r12
    cmpi r12, 0
    brne w_create_copy

    ; Emit code: ldi64 r1, <data_addr>; subi r14, 8; str r14, r1; ret.l + DOES> slot
    ; 30-byte trampoline: ldi64(11) + subi(3) + str(2) + ret.l(1) + 13 bytes DOES> slot
    ; data_addr = R0 + 30
    mov r9, r0
    addi r9, 30               ; data_addr (where data field will start)

    ; ldi64 r1, <data_addr>: F0 60 10 + 8 bytes LE
    sex  r0                   ; R(X) = HERE for STXI chain
    ldi r12, 0xF0
    glo r12
    stxi
    ldi r12, 0x60
    glo r12
    stxi
    ldi r12, 0x10
    glo r12
    stxi
    mov r13, r0               ; save imm offset for reloc tracking
    ; 8 bytes of data_addr (R9) via GLO/GHI
    glo  r9                   ; D ← R9[7:0]
    stxi                      ; byte 0
    ghi  r9                   ; D ← R9[15:8]
    stxi                      ; byte 1
    mov  r12, r9
    lsri r12, 8
    lsri r12, 8
    glo  r12                  ; D ← R9[23:16]
    stxi                      ; byte 2
    ghi  r12                  ; D ← R9[31:24]
    stxi                      ; byte 3
    lsri r12, 8
    lsri r12, 8
    glo  r12                  ; D ← R9[39:32]
    stxi                      ; byte 4
    ghi  r12                  ; D ← R9[47:40]
    stxi                      ; byte 5
    lsri r12, 8
    lsri r12, 8
    glo  r12                  ; D ← R9[55:48]
    stxi                      ; byte 6
    ghi  r12                  ; D ← R9[63:56]
    stxi                      ; byte 7
    ; subi r14, 8: 67 E0 08
    ldi r12, 0x67
    glo r12
    stxi
    ldi r12, 0xE0
    glo r12
    stxi
    ldi r12, 0x08
    glo r12
    stxi
    ; str r14, r1: 54 E1
    ldi r12, 0x54
    glo r12
    stxi
    ldi r12, 0xE1
    glo r12
    stxi
    ; ret.l: 0E
    ldi r12, 0x0E
    glo r12
    stxi

    ; DOES> slot: 13 bytes of zero padding (will be patched by DOES>)
    ldi r12, 0
    glo r12                   ; D ← 0
    stxi
    stxi
    stxi
    stxi
    stxi
    stxi
    stxi
    stxi
    stxi
    stxi
    stxi
    stxi
    stxi
    sex  r2                   ; restore XSEL

    ; Update HERE (points to data field)
    ldi64 r11, var_here
    str r11, r0

    ; Update LATEST
    ldi64 r11, dict_publication_begin
    call.l r11
    ldi64 r11, var_latest
    str r11, r1

    ; ---- DFIND cache: seed new entry (R1 = entry start) ----
    subi r15, 8
    str r15, r13              ; save reloc imm-offset
    ldi64 r11, dict_cache_seed
    call.l r11
    ldn r13, r15
    addi r15, 8

    ; --- reloc tracking ---
    mov r1, r13
    ldi64 r11, reloc_record
    call.l r11
    ldi64 r11, dict_index_notify
    call.l r11
    ret.l
w_create_err:
    ldi64 r10, str_no_name
    ldi64 r11, print_str
    call.l r11
    ret.l

; S" (IMMEDIATE) — string literal, works in both interpret and compile mode
;   Interpret mode: copies string to transient squote_buf, pushes (addr len)
;   Compile mode:   embeds the string and compiles a call to push it at runtime
;   Compiles: ldi64 r11, squote_runtime; call.l r11; <string bytes> <null>
;   Runtime: push addr+len of string to data stack
w_squote:
    ; Check STATE — interpret vs compile
    ldi64 r11, var_state
    ldn r11, r11
    cmpi r11, 0
    brne w_squote_compile

    ; ---- Interpret mode: copy string to squote_buf, push (addr len) ----
    ldi64 r11, var_to_in
    ldn r13, r11              ; >IN
    inc r13                   ; skip delimiter space
    ldi64 r9, tib_buffer
    ldi64 r10, squote_buf     ; R10 = destination buffer
    ldi r12, 0                ; R12 = length counter
sq_interp_loop:
    ldi64 r11, var_tib_len
    ldn r7, r11
    cmp r13, r7
    breq sq_interp_done       ; hit EOL without closing quote
    mov r11, r9
    add r11, r13
    ld.b r1, r11
    inc r13
    cmpi r1, 0x22             ; '"'
    breq sq_interp_done
    ; copy byte to squote_buf
    mov r11, r10
    add r11, r12
    st.b r11, r1
    inc r12
    ; clamp at 255 to avoid overrun
    cmpi r12, 255
    breq sq_interp_done
    br sq_interp_loop
sq_interp_done:
    ; null-terminate the buffer
    mov r11, r10
    add r11, r12
    ldi r1, 0
    st.b r11, r1
    ; push addr
    subi r14, 8
    str r14, r10
    ; push len
    subi r14, 8
    str r14, r12
    ; update >IN
    ldi64 r11, var_to_in
    str r11, r13
    ret.l

w_squote_compile:
    ; ---- Compile mode (original behaviour) ----
    ; Compile call to runtime helper
    ldi64 r1, squote_runtime
    ldi64 r11, compile_call
    call.l r11
    ; Now scan input for closing " and compile each byte.  The scan ends
    ; at the active length, as every other reader of the input does: the
    ; bytes past it belong to earlier lines.
    ldi64 r11, var_to_in
    ldn r13, r11              ; >IN
    ldi64 r9, tib_buffer
    ; Skip the leading space delimiter (ANS Forth: S" skips one space)
    ldi64 r11, var_tib_len
    ldn r7, r11
    cmp r13, r7
    breq sq_done              ; S" ends the line: an empty string
    mov r11, r9
    add r11, r13
    ld.b r1, r11
    cmpi r1, 0x20
    brne sq_scan
    inc r13
sq_scan:
    ldi64 r11, var_tib_len
    ldn r7, r11
    cmp r13, r7
    breq sq_done              ; hit EOL without closing quote
    mov r11, r9
    add r11, r13
    ld.b r1, r11
    cmpi r1, 0                ; a NUL in the line ends the string as well
    breq sq_done
    cmpi r1, 0x22             ; '"' ?
    breq sq_done_skip
    ; compile this byte
    ldi64 r11, compile_byte
    call.l r11
    inc r13
    br sq_scan
sq_done_skip:
    inc r13                   ; skip past closing "
sq_done:
    ; compile null terminator
    ldi r1, 0
    ldi64 r11, compile_byte
    call.l r11
    ; update >IN
    ldi64 r11, var_to_in
    str r11, r13
    ret.l

; squote_runtime: called at runtime.  Return address on RSP = string address.
;   Scan to null, compute length, push (addr len), patch return past string.
; --- dictionary header so binimg can resolve compile_call references ---
d_squote_runtime:
    .dq d_task_count
    .db 4
    .ascii "(S\")"
squote_runtime:
    ldn r10, r15              ; R10 = string start
    mov r9, r10               ; R9 = scan pointer
sqr_scan:
    ld.b r1, r9
    cmpi r1, 0
    breq sqr_found
    inc r9
    br sqr_scan
sqr_found:
    ; R10 = string start, R9 = null position
    mov r1, r9
    sub r1, r10               ; R1 = length
    ; Push addr
    subi r14, 8
    str r14, r10
    ; Push len
    subi r14, 8
    str r14, r1
    ; Patch return address past null
    inc r9                    ; skip null
    str r15, r9
    ret.l

; 0> ( n -- flag ) true if n > 0
w_zero_gt:
    ldn r1, r14               ; TOS
    ; zero? → false
    cmpi r1, 0
    breq w_zero_gt_false
    ; negative? check sign bit
    mov r0, r1
    lsri r0, 8
    lsri r0, 8
    lsri r0, 8
    lsri r0, 8
    lsri r0, 8
    lsri r0, 8
    lsri r0, 8
    andi r0, 0x80
    cmpi r0, 0
    brne w_zero_gt_false      ; sign bit set → negative → false
    ; positive nonzero → true
    ldi r1, 0
    dec r1                    ; -1 (true)
    str r14, r1
    ret.l
w_zero_gt_false:
    ldi r1, 0
    str r14, r1
    ret.l

; <> ( a b -- flag ) not equal
w_not_equal:
    ldn r1, r14               ; b
    addi r14, 8
    ldn r7, r14               ; a
    cmp r7, r1
    breq w_ne_false
    ldi r1, 0
    dec r1                    ; -1 (true)
    str r14, r1
    ret.l
w_ne_false:
    ldi r1, 0
    str r14, r1
    ret.l

; 0<> ( n -- flag ) true if n ≠ 0
w_zero_ne:
    ldn r1, r14
    cmpi r1, 0
    brne w_zne_true
    ldi r1, 0
    str r14, r1
    ret.l
w_zne_true:
    ldi r1, 0
    dec r1
    str r14, r1
    ret.l

; ?DUP ( x -- x x | 0 ) duplicate if nonzero
w_qdup:
    ldn r1, r14
    cmpi r1, 0
    breq w_qdup_done
    subi r14, 8
    str r14, r1
w_qdup_done:
    ret.l

; MIN ( a b -- min )
w_min:
    ldn r1, r14               ; b
    addi r14, 8
    ldn r7, r14               ; a
    cmp r7, r1
    ; Signed less-than is N xor V after CMP.  The architectural G/LE
    ; conditions are unsigned, so derive the signed condition explicitly.
    ldi r0, 0
    csrr r0, 0x00             ; FLAGS
    mov r11, r0
    lsri r11, 2
    andi r11, 0x01            ; N
    lsri r0, 3
    andi r0, 0x01             ; V
    xor r11, r0
    cmpi r11, 0
    brne w_min_done            ; a < b, keep a
    mov r7, r1                ; a >= b, use b
w_min_done:
    str r14, r7
    ret.l

; MAX ( a b -- max )
w_max:
    ldn r1, r14               ; b
    addi r14, 8
    ldn r7, r14               ; a
    cmp r7, r1
    ; Signed less-than is N xor V after CMP.
    ldi r0, 0
    csrr r0, 0x00             ; FLAGS
    mov r11, r0
    lsri r11, 2
    andi r11, 0x01            ; N
    lsri r0, 3
    andi r0, 0x01             ; V
    xor r11, r0
    cmpi r11, 0
    breq w_max_done            ; a >= b, keep a
    mov r7, r1                ; a < b, use b
w_max_done:
    str r14, r7
    ret.l

; CELLS ( n -- n*8 )
w_cells:
    ldn r1, r14
    lsli r1, 3                ; * 8
    str r14, r1
    ret.l

; CELL+ ( a -- a+8 )
w_cell_plus:
    ldn r1, r14
    addi r1, 8
    str r14, r1
    ret.l

; +! ( n addr -- ) add n to contents of addr
w_plus_store:
    ldn r1, r14               ; addr
    addi r14, 8
    ldn r7, r14               ; n
    addi r14, 8
    ldn r9, r1                ; fetch current value
    add r9, r7                ; add
    str r1, r9                ; store back
    ret.l

; 2* ( n -- n*2 )
w_two_star:
    ldn r1, r14
    lsli r1, 1
    str r14, r1
    ret.l

; CMOVE ( src dst u -- ) copy u bytes from src to dst (forward)
w_cmove:
    ldn r0, r14               ; u → R0 (implicit length)
    addi r14, 8
    ldn r7, r14               ; dst → Rd
    addi r14, 8
    ldn r9, r14               ; src → Rs
    addi r14, 8
    cmove r7, r9              ; EXT.STRING: forward block copy
    ret.l

; CMOVE> ( src dst u -- ) copy u bytes, high-to-low (backward)
w_cmove_up:
    ldn r0, r14               ; u → R0 (implicit length)
    addi r14, 8
    ldn r7, r14               ; dst → Rd
    addi r14, 8
    ldn r9, r14               ; src → Rs
    addi r14, 8
    cmove> r7, r9             ; EXT.STRING: backward block copy
    ret.l

; -ROT ( a b c -- c a b )
w_neg_rot:
    ldn r1, r14               ; c
    mov r11, r14
    addi r11, 8
    ldn r7, r11               ; b
    mov r9, r14
    addi r9, 16
    ldn r13, r9               ; a
    str r14, r7               ; TOS = b
    str r11, r13              ; NOS = a
    str r9, r1                ; 3OS = c
    ret.l

; BL ( -- 32 ) blank constant
w_bl:
    ldi r1, 32
    subi r14, 8
    str r14, r1
    ret.l

; TRUE ( -- -1 )
w_true:
    ldi r1, 0
    dec r1
    subi r14, 8
    str r14, r1
    ret.l

; FALSE ( -- 0 )
w_false:
    ldi r1, 0
    subi r14, 8
    str r14, r1
    ret.l

; WORD ( char "ccc<char>" -- c-addr )
;   Parse input delimited by char, store counted string at HERE.
;   Does NOT advance HERE — the string is transient.
;   Reserved GPRs: R2(XSEL), R3(PC/PSEL), R4(emit), R5(key),
;                  R6(hexprint), R8(UART), R14(DSP), R15(RSP).
w_word_forth:
    ; Pop delimiter into R13
    ldn r13, r14
    addi r14, 8
    ; Get >IN → R0
    ldi64 r11, var_to_in
    ldn r0, r11
    ; Get TIB base → R9
    ldi64 r9, tib_buffer
    ; Get #TIB → R7
    ldi64 r11, var_tib_len
    ldn r7, r11
    ; R10 = HERE (destination for counted string)
    ldi64 r11, var_here
    ldn r10, r11
    ; Save HERE start in R1 (will be c-addr to return)
    mov r1, r10
    ; Skip leading delimiters
wd_skip:
    cmp r0, r7
    breq wd_scan_start
    brgt wd_scan_start
    mov r11, r9
    add r11, r0
    ld.b r11, r11
    cmp r11, r13
    brne wd_scan_start
    inc r0
    br wd_skip

    ; First measure the exact transient span without writing at HERE.  WORD
    ; does not advance HERE, but its counted string and terminator still must
    ; not cross the active dictionary ceiling.
wd_scan_start:
    subi r15, 8
    str r15, r0               ; token start offset
    ldi r12, 0                ; character count
wd_scan:
    cmp r0, r7
    breq wd_scanned
    brgt wd_scanned
    mov r11, r9
    add r11, r0
    ld.b r11, r11
    cmp r11, r13
    breq wd_scan_trail
    inc r12
    inc r0
    br wd_scan
wd_scan_trail:
    inc r0                    ; skip past trailing delimiter
wd_scanned:
    mov r13, r0               ; final >IN

    ; Count byte + token bytes + trailing NUL.
    mov r0, r1
    mov r7, r12
    addi r7, 2
    ldi64 r11, dict_preflight
    call.l r11

    ldn r0, r15               ; token start offset
    addi r15, 8
    mov r10, r1
    inc r10                   ; destination after count byte
    ldi r7, 0
wd_copy:
    cmp r7, r12
    breq wd_done
    mov r11, r9
    add r11, r0
    add r11, r7
    ld.b r11, r11
    st.b r10, r11
    inc r10
    inc r7
    br wd_copy
wd_done:
    ; Store count byte at c-addr (saved in R1)
    st.b r1, r12
    ; Null-terminate after the string
    ldi r11, 0
    st.b r10, r11
    ; Update >IN
    ldi64 r11, var_to_in
    str r11, r13
    ; Push c-addr (R1 = HERE at entry)
    subi r14, 8
    str r14, r1
    ret.l

; =====================================================================
;  VARIABLE, CONSTANT
; =====================================================================

; VARIABLE ( "name" -- )
;   Creates a word that pushes address of an 8-byte cell.
;   : VARIABLE CREATE 8 ALLOT ;
;   But implemented natively for simplicity.
w_variable:
    ; Parse name
    ldi64 r11, parse_word
    call.l r11
    cmpi r12, 0
    lbreq w_colon_err
    ldi64 r0, 128
    cmp r12, r0
    lbrcs w_name_too_long

    ; Build dictionary entry header (same as : does)
    ldi64 r11, var_here
    ldn r0, r11               ; R0 = HERE = entry start
    mov r7, r12
    addi r7, 34                ; header (9+name) + code (17) + cell (8)
    ldi64 r11, dict_preflight
    call.l r11
    mov r13, r0               ; save entry start

    ; Link
    ldi64 r11, var_latest
    ldn r1, r11
    str r0, r1
    addi r0, 8

    ; Flags+len
    st.b r0, r12
    inc r0

    ; Copy name
    ldi r1, 0
w_var_copy:
    cmp r1, r12
    breq w_var_name_done
    mov r7, r9
    add r7, r1
    ld.b r7, r7
    st.b r0, r7
    inc r0
    inc r1
    br w_var_copy
w_var_name_done:
    ; Code: push address of the data cell that follows the ret.l
    ; We'll emit: ldi64 r1, <data_addr>; subi r14, 8; str r14, r1; ret.l
    ; But we don't know data_addr yet. So we emit the code, then the data.
    ; data_addr = current pos + 16 + 1  (16 for ldi64+subi+str, 1 for ret.l)
    ; Actually: ldi64(11) + subi(3) + str(2) + ret.l(1) = 17 bytes
    ; data_addr = R0 + 17
    mov r1, r0
    addi r1, 17

    ; Save R0 (code start), emit ldi64 r1 for data addr
    ; ldi64 r1: 0xF0 0x60 0x10
    sex  r0                   ; R(X) = HERE for STXI chain
    ldi r7, 0xF0
    glo r7
    stxi
    ldi r7, 0x60
    glo r7
    stxi
    ldi r7, 0x10
    glo r7
    stxi
    mov r9, r0                ; save imm offset for reloc tracking
    ; 8 bytes of data_addr (R1) via GLO/GHI
    glo  r1                   ; D ← R1[7:0]
    stxi                      ; byte 0
    ghi  r1                   ; D ← R1[15:8]
    stxi                      ; byte 1
    mov  r7, r1
    lsri r7, 8
    lsri r7, 8
    glo  r7                   ; D ← R1[23:16]
    stxi                      ; byte 2
    ghi  r7                   ; D ← R1[31:24]
    stxi                      ; byte 3
    lsri r7, 8
    lsri r7, 8
    glo  r7                   ; D ← R1[39:32]
    stxi                      ; byte 4
    ghi  r7                   ; D ← R1[47:40]
    stxi                      ; byte 5
    lsri r7, 8
    lsri r7, 8
    glo  r7                   ; D ← R1[55:48]
    stxi                      ; byte 6
    ghi  r7                   ; D ← R1[63:56]
    stxi                      ; byte 7
    ; subi r14, 8: 0x67 0xE0 0x08
    ldi r7, 0x67
    glo r7
    stxi
    ldi r7, 0xE0
    glo r7
    stxi
    ldi r7, 0x08
    glo r7
    stxi
    ; str r14, r1: 0x54 0xE1
    ldi r7, 0x54
    glo r7
    stxi
    ldi r7, 0xE1
    glo r7
    stxi
    ; ret.l: 0x0E
    ldi r7, 0x0E
    glo r7
    stxi
    sex  r2                   ; restore XSEL
    ; Now R0 = data cell address. Initialize to 0.
    ldi r1, 0
    str r0, r1
    addi r0, 8
    ; Update HERE and LATEST
    ldi64 r11, var_here
    str r11, r0
    ldi64 r11, dict_publication_begin
    call.l r11
    ldi64 r11, var_latest
    str r11, r13

    ; ---- DFIND cache: seed new entry (R13 = entry start → R1) ----
    mov r1, r13               ; dict_cache_seed takes R1
    subi r15, 8
    str r15, r9               ; save reloc imm-offset
    ldi64 r11, dict_cache_seed
    call.l r11
    ldn r9, r15
    addi r15, 8

    ; --- reloc tracking ---
    mov r1, r9
    ldi64 r11, reloc_record
    call.l r11
    ldi64 r11, dict_index_notify
    call.l r11
    ret.l

; CONSTANT ( n "name" -- )
;   Creates a word that pushes n.
;   Note: value is saved in R10 because parse_word clobbers R13,
;   and R8 is the global UART TX address.
w_constant:
    ; Get value from stack
    ldn r10, r14              ; n → R10 (safe across parse_word)
    addi r14, 8
    ; Parse name
    ldi64 r11, parse_word
    call.l r11
    cmpi r12, 0
    lbreq w_colon_err
    ldi64 r0, 128
    cmp r12, r0
    lbrcs w_name_too_long

    ; Build dictionary entry header
    ldi64 r11, var_here
    ldn r0, r11
    mov r7, r12
    addi r7, 26                ; header (9+name) + literal (16) + return (1)
    ldi64 r11, dict_preflight
    call.l r11
    mov r1, r0                ; save entry start

    ; push entry start
    subi r14, 8
    str r14, r1

    ; Link
    ldi64 r11, var_latest
    ldn r1, r11
    str r0, r1
    addi r0, 8

    ; Flags+len
    st.b r0, r12
    inc r0

    ; Copy name
    ldi r1, 0
w_const_copy:
    cmp r1, r12
    breq w_const_name_done
    mov r7, r9
    add r7, r1
    ld.b r7, r7
    st.b r0, r7
    inc r0
    inc r1
    br w_const_copy
w_const_name_done:
    ; Update HERE
    ldi64 r11, var_here
    str r11, r0
    ; Code: compile literal push of R10 (the saved value) then ret.l
    mov r1, r10
    ldi64 r11, compile_literal
    call.l r11
    ldi64 r11, compile_ret
    call.l r11
    ; Set LATEST
    ldi64 r11, dict_publication_begin
    call.l r11
    ldn r1, r14               ; entry start
    addi r14, 8
    ldi64 r11, var_latest
    str r11, r1
    ; ---- DFIND cache: seed new entry (R1 = entry start) ----
    ldi64 r11, dict_cache_seed
    call.l r11
    ldi64 r11, dict_index_notify
    call.l r11
    ret.l

; =====================================================================
;  String Words
; =====================================================================

; TYPE ( addr len -- ) print counted string
w_type:
    ldn r12, r14              ; len
    addi r14, 8
    ldn r9, r14               ; addr
    addi r14, 8
w_type_loop:
    cmpi r12, 0
    breq w_type_done
    ld.b r1, r9
    sep  r4
    inc r9
    dec r12
    br w_type_loop
w_type_done:
    ret.l

; SPACE ( -- ) emit a space
w_space:
    ldi r1, 0x20
    sep  r4
    ret.l

; SPACES ( n -- ) emit n spaces
w_spaces:
    ldn r12, r14
    addi r14, 8
w_spaces_loop:
    cmpi r12, 0
    breq w_spaces_done
    ldi r1, 0x20
    sep  r4
    dec r12
    br w_spaces_loop
w_spaces_done:
    ret.l

; \ (backslash comment, IMMEDIATE) — skip rest of input line
;   Works in both interpret and compile modes.
w_backslash:
    ldi64 r11, var_tib_len
    ldn r0, r11               ; R0 = TIB-LEN
    ldi64 r11, var_to_in
    str r11, r0               ; >IN = TIB-LEN (skip rest of line)
    ret.l

; ( (paren comment, IMMEDIATE) — skip until matching )
;   Supports nested parens: ( outer ( inner ) still comment ) works.
;   Works in both interpret and compile modes.
w_paren:
    ldi64 r9, tib_buffer
    ldi64 r11, var_to_in
    ldn r13, r11              ; R13 = >IN
    ldi64 r11, var_tib_len
    ldn r12, r11              ; R12 = TIB-LEN
    ldi r0, 1                 ; depth = 1 (the opening paren already consumed)
w_paren_scan:
    cmp r13, r12
    breq w_paren_done         ; hit end of line without matching )
    mov r11, r9
    add r11, r13
    ld.b r1, r11
    inc r13
    cmpi r1, 0x28             ; '(' — nested open
    brne w_paren_not_open
    addi r0, 1                ; depth++
    br w_paren_scan
w_paren_not_open:
    cmpi r1, 0x29             ; ')'
    brne w_paren_scan
    subi r0, 1                ; depth--
    cmpi r0, 0
    brne w_paren_scan         ; still nested, keep scanning
w_paren_done:
    ldi64 r11, var_to_in
    str r11, r13              ; update >IN past the )
    ret.l

; ." (IMMEDIATE) — print or compile inline string
;   Interpret mode: reads chars until " and prints them immediately.
;   Compile mode:   embeds the string and compiles a call to print it.
;   Compiles: ldi64 r11, dotquote_runtime; call.l r11; <bytes> <null>
;
; Fixed: delimiter space is now correctly skipped (ANS Forth compliant).
; Both interpret and compile paths skip one space after .' before
; scanning for the closing quote.  See ROADMAP item 33.
w_dotquote:
    ; Check STATE — interpret vs compile
    ldi64 r11, var_state
    ldn r11, r11
    cmpi r11, 0
    brne w_dotquote_compile

    ; ---- Interpret mode: print chars immediately ----
    ldi64 r11, var_to_in
    ldn r13, r11              ; >IN
    inc r13                   ; skip delimiter space
    ldi64 r9, tib_buffer
dq_interp_loop:
    ldi64 r11, var_tib_len
    ldn r7, r11
    cmp r13, r7
    breq dq_interp_done       ; hit EOL without closing quote
    mov r11, r9
    add r11, r13
    ld.b r1, r11
    inc r13
    cmpi r1, 0x22             ; '"'
    breq dq_interp_done
    sep  r4                 ; emit_char
    br dq_interp_loop
dq_interp_done:
    ldi64 r11, var_to_in
    str r11, r13
    ret.l

w_dotquote_compile:
    ; ---- Compile mode (original behaviour) ----
    ; Emits: ldi64 r11, dotquote_runtime; call.l r11; <string bytes> <null>
    ldi64 r1, dotquote_runtime
    ldi64 r11, compile_call
    call.l r11
    ; Now read chars from input and compile them as bytes until "
    ldi64 r11, var_to_in
    ldn r13, r11              ; >IN
    inc r13                   ; skip delimiter space
    ldi64 r9, tib_buffer
dq_scan:
    ldi64 r11, var_tib_len
    ldn r7, r11
    cmp r13, r7
    breq dq_end               ; hit EOL without closing quote
    mov r11, r9
    add r11, r13
    ld.b r1, r11
    inc r13
    cmpi r1, 0x22             ; '"'
    breq dq_end
    ; Compile this byte
    ldi64 r11, compile_byte
    call.l r11
    br dq_scan
dq_end:
    ; Compile null terminator
    ldi r1, 0
    ldi64 r11, compile_byte
    call.l r11
    ; Update >IN
    ldi64 r11, var_to_in
    str r11, r13
    ret.l

; dotquote_runtime: called by compiled ." code.
;   The return address on RSP points to the start of the string.
;   We print it, then adjust the return address past the null.
dotquote_runtime:
    ; The call.l pushed the return address onto RSP (R15).
    ; Return addr = address right after the call.l instruction = string start
    ldn r10, r15              ; R10 = string address
    ; Print the string
    ldi64 r11, print_str
    call.l r11
    ; R10 was advanced by print_str? No, print_str doesn't modify R10 in a useful way.
    ; We need to scan past the null to find the new return address.
    ldn r10, r15              ; reload string start
dqrt_scan:
    ld.b r1, r10
    inc r10
    cmpi r1, 0
    brne dqrt_scan
    ; R10 now points past the null — this is the real return address
    str r15, r10
    ret.l

; ACCEPT ( addr max -- n ) read up to max chars into addr, return count
;   A CR or LF ends the line.  A BS or DEL drops the last byte stored
;   through line_rubout, read_line's edit.  Every other byte is stored and
;   echoed.  The count lives in R12, where line_rubout keeps it, and the
;   max in R10: key_char returns its byte in R1 and uses R11 and R13 for
;   the UART, and emit_char changes no register.
w_accept:
    ldn r10, r14              ; max
    addi r14, 8
    ldn r9, r14               ; addr
    addi r14, 8
    ldi r12, 0                ; count
w_accept_loop:
    cmp r12, r10
    breq w_accept_done
    sep  r5                 ; key -> R1
    cmpi r1, 0x0D
    breq w_accept_done
    cmpi r1, 0x0A
    breq w_accept_done
    cmpi r1, 0x08
    breq w_accept_rubout
    cmpi r1, 0x7F
    breq w_accept_rubout
    mov r7, r9
    add r7, r12
    st.b r7, r1
    inc r12
    sep  r4                 ; echo
    br w_accept_loop
w_accept_rubout:
    ldi64 r11, line_rubout
    call.l r11
    br w_accept_loop
w_accept_done:
    ldi64 r11, print_crlf
    call.l r11
    subi r14, 8
    str r14, r12              ; push count
    ret.l

; =====================================================================
;  NIC Words
; =====================================================================

; NIC base = MMIO_BASE + 0x0400 = 0xFFFF_FF00_0000_0400

; NET-STATUS ( -- status )  read NIC STATUS register
w_net_status:
    ldi64 r11, 0xFFFF_FF00_0000_0401
    ld.b r1, r11
    subi r14, 8
    str r14, r1
    ret.l

; NET-SEND ( addr len -- )  send a frame via NIC DMA
w_net_send:
    ldn r12, r14              ; len
    addi r14, 8
    ldn r9, r14               ; addr
    addi r14, 8
    ldi64 r11, 0xFFFF_FF00_0000_0400
    ; Write DMA addr (8 bytes LE at offset 0x02) [Phase 7: dedup helper]
    mov r0, r11
    addi r0, 2
    mov r1, r9
    ldi64 r11, write_mmio_addr8_le
    call.l r11
    ldi64 r11, 0xFFFF_FF00_0000_0400  ; reload NIC base
    ; Write frame length (16-bit at offset 0x0A)
    mov r0, r11
    addi r0, 0x0A
    mov r1, r12
    st.b r0, r1
    inc r0
    mov r7, r12
    lsri r7, 8
    st.b r0, r7
    ; Send command (0x01 at offset 0x00)
    ldi r1, 0x01
    st.b r11, r1
    ret.l

; NET-RECV ( addr -- len )  receive a frame via NIC DMA
;   Returns 0 if no frame is available.  RTL DMA completes asynchronously;
;   STATUS bit 4 remains set until FRAME_LEN and all destination bytes are
;   committed.  Native devices complete synchronously and never expose bit 4.
w_net_recv:
    ldn r9, r14               ; addr
    addi r14, 8
    ldi64 r11, 0xFFFF_FF00_0000_0400
    ; Check STATUS for RX available (bit 1)
    mov r0, r11
    inc r0
    ld.b r1, r0
    mov r7, r1
    andi r7, 0x02
    cmpi r7, 0
    breq w_net_recv_none
    ; Write DMA addr (8 bytes LE at offset 0x02) [Phase 7: dedup helper]
    mov r0, r11
    addi r0, 2
    mov r1, r9
    ldi64 r11, write_mmio_addr8_le
    call.l r11
    ldi64 r11, 0xFFFF_FF00_0000_0400  ; reload NIC base
    ; RECV command
    ldi r1, 0x02
    st.b r11, r1
    ; Wait for RX DMA completion before observing FRAME_LEN or destination RAM.
w_net_recv_dma_wait:
    mov r0, r11
    inc r0
    ld.b r1, r0
    andi r1, 0x10
    cmpi r1, 0
    brne w_net_recv_dma_wait
    ; Read frame length
    mov r0, r11
    addi r0, 0x0A
    ld.b r1, r0
    inc r0
    ld.b r7, r0
    lsli r7, 8
    or r1, r7
    subi r14, 8
    str r14, r1
    ret.l
w_net_recv_none:
    ldi r1, 0
    subi r14, 8
    str r14, r1
    ret.l

; NET-MAC@ ( -- addr )  push address of MAC (in MMIO space, 6 bytes at NIC+0x0E)
w_net_mac:
    ldi64 r1, 0xFFFF_FF00_0000_040E
    subi r14, 8
    str r14, r1
    ret.l

; =====================================================================
;  Storage device words
; =====================================================================
; Storage base = MMIO_BASE + 0x0200 = 0xFFFF_FF00_0000_0200
;
; Register map:
;   +0x00  CMD       (W)   0x01=READ, 0x02=WRITE
;   +0x01  STATUS    (R)   bit7=present, bit0=busy, bit1=error
;   +0x02  SECTOR_0  (RW)  sector number (4 bytes LE)
;   +0x06  DMA_ADDR  (RW)  DMA address (8 bytes LE)
;   +0x0E  SEC_COUNT (RW)  number of sectors
;   +0x0F  DATA      (RW)  byte-at-a-time port
;   +0x11  TOTAL     (R)   attached media sector count (4 bytes LE)
;   +0x15  RESULT    (R)   terminal result (bit7=partial)
;   +0x16  COMPLETE  (R)   terminal generation (4 bytes LE)
;   +0x1A  MEDIA_GEN (R)   attachment generation (4 bytes LE)
;   +0x1E  CAPS      (R)   backend/controller capabilities
;   +0x1F  TRANSFERRED (R) confirmed sectors in last controller request
;   +0x20  EXPECTED_MEDIA_GEN (RW) guarded command generation (4 bytes LE)
;   +0x24  GUARDED_CMD (W) atomically check generation and issue command

; DISK@ ( -- status )  read storage STATUS register
w_disk_status:
    ldi64 r11, 0xFFFF_FF00_0000_0201
    ld.b r1, r11
    subi r14, 8
    str r14, r1
    ret.l

; DISK-SEC! ( sector -- )  set sector number (32-bit)
w_disk_sec_store:
    ldn r1, r14
    addi r14, 8
    ldi64 r11, 0xFFFF_FF00_0000_0202
    ; Write 4 bytes LE via STXI
    sex  r11                  ; R(X) = disk MMIO offset
    glo  r1                   ; D ← R1[7:0]
    stxi                      ; byte 0
    ghi  r1                   ; D ← R1[15:8]
    stxi                      ; byte 1
    mov  r7, r1
    lsri r7, 8
    lsri r7, 8
    glo  r7                   ; D ← R1[23:16]
    stxi                      ; byte 2
    ghi  r7                   ; D ← R1[31:24]
    stxi                      ; byte 3
    sex  r2                   ; restore XSEL
    ret.l

; DISK-DMA! ( addr -- )  set DMA address (64-bit)
w_disk_dma_store:
    ldn r1, r14
    addi r14, 8
    ldi64 r11, 0xFFFF_FF00_0000_0206
    ; Write 8 bytes LE via STXI
    sex  r11                  ; R(X) = disk MMIO offset
    glo  r1                   ; D ← R1[7:0]
    stxi                      ; byte 0
    ghi  r1                   ; D ← R1[15:8]
    stxi                      ; byte 1
    mov  r7, r1
    lsri r7, 8
    lsri r7, 8
    glo  r7                   ; D ← R1[23:16]
    stxi                      ; byte 2
    ghi  r7                   ; D ← R1[31:24]
    stxi                      ; byte 3
    mov  r7, r1
    lsri r7, 8
    lsri r7, 8
    lsri r7, 8
    lsri r7, 8
    glo  r7                   ; D ← R1[39:32]
    stxi                      ; byte 4
    ghi  r7                   ; D ← R1[47:40]
    stxi                      ; byte 5
    lsri r7, 8
    lsri r7, 8
    glo  r7                   ; D ← R1[55:48]
    stxi                      ; byte 6
    ghi  r7                   ; D ← R1[63:56]
    stxi                      ; byte 7
    sex  r2                   ; restore XSEL
    ret.l

; DISK-N! ( count -- )  set sector count
w_disk_n_store:
    ldn r1, r14
    addi r14, 8
    ldi64 r11, 0xFFFF_FF00_0000_020E
    st.b r11, r1
    ret.l

; DISK-READ ( -- )  execute READ command (DMA from disk to RAM)
w_disk_read:
    ldi64 r11, 0xFFFF_FF00_0000_0200
    ldi r1, 0x01
    st.b r11, r1
    ret.l

; DISK-WRITE ( -- )  execute WRITE command (DMA from RAM to disk)
w_disk_write:
    ldi64 r11, 0xFFFF_FF00_0000_0200
    ldi r1, 0x02
    st.b r11, r1
    ret.l

; DISK-FLUSH ( -- )  issue raw backend FLUSH command (cmd 0xFF)
w_disk_flush:
    ldi64 r11, 0xFFFF_FF00_0000_0200
    ldi r1, 0xFF
    st.b r11, r1
    ret.l

; DISK-SECTORS ( -- count )  attached media capacity in 512-byte sectors
w_disk_sectors:
    ldi64 r11, 0xFFFF_FF00_0000_0211
    ld.b r1, r11
    inc r11
    ld.b r7, r11
    lsli r7, 8
    or r1, r7
    inc r11
    ld.b r7, r11
    lsli r7, 8
    lsli r7, 8
    or r1, r7
    inc r11
    ld.b r7, r11
    lsli r7, 8
    lsli r7, 8
    lsli r7, 8
    or r1, r7
    subi r14, 8
    str r14, r1
    ret.l

; DISK-MEDIA-GEN ( -- generation )  current attachment generation (u32)
w_disk_media_gen:
    ldi64 r11, 0xFFFF_FF00_0000_021A
    ldi64 r0, read_mmio_u32_le
    call.l r0
    subi r14, 8
    str r14, r7
    ret.l

; DISK-CAPS ( -- caps )  controller capability bits
w_disk_caps:
    ldi64 r11, 0xFFFF_FF00_0000_021E
    ld.b r1, r11
    subi r14, 8
    str r14, r1
    ret.l

; =====================================================================
;  FSLOAD — load and evaluate a file from MP64FS disk
; =====================================================================

; Stable storage result values.  The checked words return the controller's
; RESULT byte verbatim; BIOS-generated validation and timeout failures use the
; same low-seven-bit cause values.  Bit 7 denotes a partially applied public
; request.
;   00 OK                 08 WRITE_PROTECTED
;   01 NO_MEDIA           09 MEDIA_FAILURE
;   02 UNSUPPORTED        0A TIMEOUT
;   03 INVALID_COUNT      0B MEDIA_REMOVED
;   04 LBA_RANGE          0C RESET_ABORTED
;   05 ADDRESS_OVERFLOW   0D FLUSH_FAILURE
;   06 DMA_INVALID        0E INTERNAL
;   07 DMA_FAILURE        80 PARTIAL
;
; The poll bound is deliberately finite even before KDOS has installed its
; cooperative scheduler.  Controller operations normally complete far below
; this bound; a timeout sends RESET so a stranded command cannot poison the
; next checked caller.

; disk_lock_acquire: acquire machine-wide filesystem spinlock 2.
;   Returns R0 = 0 on success, 0x0A on bounded contention timeout.
;   Clobbers R7, R11, R12.
disk_lock_acquire:
    ldi64 r12, 1048576
disk_lock_acquire_loop:
    ldi64 r11, 0xFFFF_FF00_0000_0608
    ld.b r7, r11
    cmpi r7, 0
    breq disk_lock_acquire_ok
    dec r12
    cmpi r12, 0
    lbrne disk_lock_acquire_loop
    ldi r0, 0x0A
    ret.l
disk_lock_acquire_ok:
    ldi r0, 0
    ret.l

; disk_lock_release: release machine-wide filesystem spinlock 2.
disk_lock_release:
    ldi64 r11, 0xFFFF_FF00_0000_0609
    ldi r7, 1
    st.b r11, r7
    ret.l

; disk_dma_span_status: validate a complete DMA byte span before chunking.
;   R9 = first byte, R10 = byte count (>0)
;   Returns R0 = 0, ADDRESS_OVERFLOW, or DMA_INVALID.
;   A legal span must fit wholly in exactly one Bank 0, external, HBW, or VRAM
;   physical window advertised by SysInfo.
;   Clobbers R1, R7, R11, R12, R13.
disk_dma_span_status:
    mov r13, r10
    dec r13                   ; inclusive last-byte offset
    add r13, r9               ; inclusive last byte
    cmp r13, r9
    lbrcc disk_dma_span_overflow

    ; Bank 0: [0, R2)
    cmp r9, r2
    breq disk_dma_check_ext
    brgt disk_dma_check_ext
    cmp r13, r2
    lbrcc disk_dma_span_ok

disk_dma_check_ext:
    ldi64 r11, 0xFFFF_FF00_0000_0338
    ldn r1, r11               ; external base
    addi r11, 8
    ldn r7, r11               ; external size
    cmpi r7, 0
    breq disk_dma_check_hbw
    mov r12, r1
    add r12, r7               ; external limit
    cmp r12, r1
    brle disk_dma_check_hbw
    cmp r9, r1
    breq disk_dma_ext_start_ok
    brgt disk_dma_ext_start_ok
    lbr disk_dma_check_hbw
disk_dma_ext_start_ok:
    cmp r13, r12
    lbrcc disk_dma_span_ok

disk_dma_check_hbw:
    ldi64 r11, 0xFFFF_FF00_0000_0320
    ldn r1, r11               ; HBW base
    addi r11, 8
    ldn r7, r11               ; HBW size
    cmpi r7, 0
    breq disk_dma_check_vram
    mov r12, r1
    add r12, r7               ; HBW limit
    cmp r12, r1
    brle disk_dma_check_vram
    cmp r9, r1
    breq disk_dma_hbw_start_ok
    brgt disk_dma_hbw_start_ok
    lbr disk_dma_check_vram
disk_dma_hbw_start_ok:
    cmp r13, r12
    lbrcc disk_dma_span_ok

disk_dma_check_vram:
    ldi64 r11, 0xFFFF_FF00_0000_0350
    ldn r1, r11               ; VRAM base
    addi r11, 8
    ldn r7, r11               ; VRAM size
    cmpi r7, 0
    breq disk_dma_span_invalid
    mov r12, r1
    add r12, r7               ; VRAM limit
    cmp r12, r1
    brle disk_dma_span_invalid
    cmp r9, r1
    breq disk_dma_vram_start_ok
    brgt disk_dma_vram_start_ok
    lbr disk_dma_span_invalid
disk_dma_vram_start_ok:
    cmp r13, r12
    lbrcc disk_dma_span_ok

disk_dma_span_invalid:
    ldi r0, 0x06
    ret.l
disk_dma_span_overflow:
    ldi r0, 0x05
    ret.l
disk_dma_span_ok:
    ldi r0, 0
    ret.l

; disk_command_checked: submit and wait for exactly one controller command.
;   R0 = command, R1 = LBA, R9 = DMA address, R10 = expected MEDIA_GEN,
;   R12 = controller count
;   Caller owns FS lock and has validated the complete public request; the
;   controller is the one at var_disk_base, which the caller set under it.
;   Returns R0 = RESULT/TIMEOUT, R7 = TRANSFERRED.
;   COMPLETE is snapshotted only after an inherited busy command is gone, so
;   an old terminal publication cannot be mistaken for this request.
disk_command_checked:
    subi r15, 32
    str r15, r0               ; +0 command
    mov r11, r15
    addi r11, 8
    str r11, r12              ; +8 controller count
    addi r11, 16
    str r11, r10              ; +24 expected MEDIA_GEN

    ; Defense in depth for a legacy/raw command that bypassed FS lock.
    ; The poll reads STATUS through R13, set once.
    ldi64 r12, 1048576
    ldi64 r13, var_disk_base
    ldn r13, r13
    addi r13, 0x01
disk_command_wait_idle:
    ld.b r7, r13
    andi r7, 0x01
    cmpi r7, 0
    breq disk_command_idle
    dec r12
    cmpi r12, 0
    lbrne disk_command_wait_idle
    lbr disk_command_timeout_before_issue

disk_command_idle:
    ldi64 r11, var_disk_base
    ldn r11, r11
    addi r11, 0x16
    ldi64 r0, read_mmio_u32_le
    call.l r0
    mov r11, r15
    addi r11, 16
    str r11, r7               ; +16 pre-command COMPLETE

    ; FLUSH ignores transfer setup.  READ/WRITE publish the validated chunk.
    ldn r0, r15
    cmpi r0, 0xFF
    breq disk_command_issue
    ldi64 r0, var_disk_base
    ldn r0, r0
    addi r0, 0x02
    ldi64 r11, write_mmio_u32_le
    call.l r11
    ldi64 r0, var_disk_base
    ldn r0, r0
    addi r0, 0x06
    mov r1, r9
    ldi64 r11, write_mmio_addr8_le
    call.l r11
    mov r11, r15
    addi r11, 8
    ldn r12, r11
    ldi64 r11, var_disk_base
    ldn r11, r11
    addi r11, 0x0E
    st.b r11, r12

disk_command_issue:
    ; Publish the generation tuple before the atomic guarded submit.  The
    ; expected value was saved before COMPLETE reads clobbered R10.
    mov r11, r15
    addi r11, 24
    ldn r1, r11
    ldi64 r0, var_disk_base
    ldn r0, r0
    addi r0, 0x20
    ldi64 r11, write_mmio_u32_le
    call.l r11
    ldn r7, r15
    ldi64 r11, var_disk_base
    ldn r11, r11
    addi r11, 0x24
    st.b r11, r7

    ; The poll reads COMPLETE through R13, set once; the serializer keeps it.
    ldi64 r12, 1048576
    ldi64 r13, var_disk_base
    ldn r13, r13
    addi r13, 0x16
disk_command_wait_complete:
    mov r11, r13
    ldi64 r0, read_mmio_u32_le
    call.l r0
    mov r11, r15
    addi r11, 16
    ldn r1, r11
    cmp r7, r1
    lbrne disk_command_complete
    dec r12
    cmpi r12, 0
    lbrne disk_command_wait_complete

    ; Close the boundary race: accept a completion published on the final
    ; bounded iteration before deciding that this command timed out.
    ldi64 r11, var_disk_base
    ldn r11, r11
    addi r11, 0x16
    ldi64 r0, read_mmio_u32_le
    call.l r0
    mov r11, r15
    addi r11, 16
    ldn r1, r11
    cmp r7, r1
    lbrne disk_command_complete

disk_command_timeout:
    ; RESET publishes RESET_ABORTED for the active request.  The public cause
    ; remains TIMEOUT, but preserve RESET's partial bit and confirmed whole
    ; sectors so callers never mistake an uncertain prefix for zero progress.
    ; If the request completed between our final COMPLETE read and RESET
    ; acceptance, RESET is idle and clears its result.  Detect the changed
    ; generation and conservatively mark that lost terminal publication
    ; partial rather than claiming a clean timeout.
    ldi64 r11, var_disk_base
    ldn r11, r11
    ldi r7, 0x04
    st.b r11, r7
    ldi64 r11, var_disk_base
    ldn r11, r11
    addi r11, 0x15
    ld.b r1, r11
    ldi64 r11, var_disk_base
    ldn r11, r11
    addi r11, 0x1F
    ld.b r7, r11
    mov r13, r1
    andi r13, 0x7F
    cmpi r13, 0x0C
    breq disk_command_timeout_reset_result

    ; A non-RESET_ABORTED result after RESET is the cleared idle tuple.  Use
    ; COMPLETE to determine whether an unobservable terminal operation raced
    ; with RESET; save TRANSFERRED because the serializer returns in R7.
    mov r13, r7
    ldi64 r11, var_disk_base
    ldn r11, r11
    addi r11, 0x16
    ldi64 r0, read_mmio_u32_le
    call.l r0
    mov r11, r15
    addi r11, 16
    ldn r12, r11
    cmp r7, r12
    mov r7, r13
    ldi r0, 0x0A
    lbreq disk_command_return
    ori r0, 0x80
    lbr disk_command_return

disk_command_timeout_reset_result:
    andi r1, 0x80
    ldi r0, 0x0A
    or r0, r1
    lbr disk_command_return

disk_command_timeout_before_issue:
    ; An inherited raw command is not progress for this checked request.
    ldi64 r11, var_disk_base
    ldn r11, r11
    ldi r7, 0x04
    st.b r11, r7
    ldi r0, 0x0A
    ldi r7, 0
    lbr disk_command_return

disk_command_complete:
    ldi64 r11, var_disk_base
    ldn r11, r11
    addi r11, 0x15
    ld.b r0, r11              ; stable controller result, PARTIAL preserved
    addi r11, 10              ; +0x15 -> +0x1F
    ld.b r7, r11              ; confirmed whole sectors for this chunk

disk_command_return:
    addi r15, 32
    ret.l

; disk_transfer_checked: common checked READ/WRITE implementation.
;   R0 = 1 READ or 2 WRITE, R1 = starting LBA, R9 = DMA, R12 = total count,
;   R10 = caller generation, R8 = generation mode (0=snapshot, 1=bound),
;   R13 = the controller's MMIO base
;   Returns R0 = status, R13 = confirmed sectors.  R1/R9 advance only across
;   confirmed sectors and R12 is the unconfirmed remainder.
;   The complete request is validated before its first externally visible
;   chunk and FS lock 2 is held across validation, setup, all chunks, and
;   terminal result readback.
disk_transfer_checked:
    subi r15, 64
    str r15, r0               ; +0 command
    mov r11, r15
    addi r11, 8
    str r11, r1               ; +8 current LBA
    addi r11, 8
    str r11, r9               ; +16 current DMA
    addi r11, 8
    str r11, r12              ; +24 remaining sectors
    ldi r7, 0
    addi r11, 8
    str r11, r7               ; +32 confirmed sectors
    addi r11, 8
    str r11, r10              ; +40 expected/snapshotted MEDIA_GEN
    addi r11, 16
    str r11, r8               ; +56 generation mode

    ldi64 r11, disk_lock_acquire
    call.l r11
    cmpi r0, 0
    lbrne disk_transfer_return_unlocked
    ; The controller every routine below addresses while FS lock 2 is held.
    ldi64 r11, var_disk_base
    str r11, r13

    ; Presence and the precise/completion/media-generation/guard capabilities
    ; required by every checked operation.
    ldi64 r11, var_disk_base
    ldn r11, r11
    addi r11, 0x01
    ld.b r7, r11
    andi r7, 0x80
    cmpi r7, 0
    lbreq disk_transfer_no_media
    ldi64 r11, var_disk_base
    ldn r11, r11
    addi r11, 0x1E
    ld.b r7, r11
    ldn r0, r15
    cmpi r0, 1
    breq disk_transfer_check_read_caps
    andi r7, 0x7A            ; WRITE + PRECISE + COMPLETE + GEN + GUARD
    cmpi r7, 0x7A
    lbreq disk_transfer_bind_generation
    lbr disk_transfer_unsupported
disk_transfer_check_read_caps:
    andi r7, 0x79            ; READ + PRECISE + COMPLETE + GEN + GUARD
    cmpi r7, 0x79
    lbreq disk_transfer_bind_generation
    lbr disk_transfer_unsupported

disk_transfer_bind_generation:
    ; Bind every controller-sized chunk to one attachment identity while the
    ; FS lock is held.  Legacy checked words snapshot here; generation-bound
    ; words reject a stale caller generation before geometry validation.
    ldi64 r11, var_disk_base
    ldn r11, r11
    addi r11, 0x1A
    ldi64 r0, read_mmio_u32_le
    call.l r0
    mov r11, r15
    addi r11, 56
    ldn r8, r11
    cmpi r8, 0
    breq disk_transfer_snapshot_generation
    mov r11, r15
    addi r11, 40
    ldn r10, r11
    cmp r7, r10
    lbrne disk_transfer_media_removed
    lbr disk_transfer_validate_count
disk_transfer_snapshot_generation:
    mov r11, r15
    addi r11, 40
    str r11, r7

disk_transfer_validate_count:
    mov r11, r15
    addi r11, 24
    ldn r12, r11
    cmpi r12, 0
    lbreq disk_transfer_invalid_count

    ; Validate the complete LBA interval without addition overflow.
    ldi64 r11, var_disk_base
    ldn r11, r11
    addi r11, 0x11
    ldi64 r0, read_mmio_u32_le
    call.l r0                 ; R7 = attached capacity u32
    mov r11, r15
    addi r11, 8
    ldn r1, r11
    cmp r1, r7
    lbreq disk_transfer_lba_range
    lbrgt disk_transfer_lba_range
    sub r7, r1                ; sectors available from starting LBA
    cmp r12, r7
    lbrgt disk_transfer_lba_range

    ; Capacity is u32, so a valid sector count shifted by nine cannot itself
    ; overflow u64.  The span helper distinguishes end-address wrap from an
    ; otherwise unmapped/cross-window DMA interval.
    mov r10, r12
    lsli r10, 9
    mov r11, r15
    addi r11, 16
    ldn r9, r11
    ldi64 r11, disk_dma_span_status
    call.l r11
    cmpi r0, 0
    lbrne disk_transfer_release

disk_transfer_next_chunk:
    mov r11, r15
    addi r11, 24
    ldn r12, r11
    cmpi r12, 0
    lbreq disk_transfer_success
    ldi64 r11, var_disk_base
    ldn r11, r11
    addi r11, 0x1A
    ldi64 r0, read_mmio_u32_le
    call.l r0
    mov r11, r15
    addi r11, 40
    ldn r10, r11
    cmp r7, r10
    lbrne disk_transfer_media_removed
    ldi r7, 255
    cmp r12, r7
    brle disk_transfer_batch_ready
    ldi r12, 255
disk_transfer_batch_ready:
    mov r11, r15
    addi r11, 48
    str r11, r12              ; +48 active batch

    ldn r0, r15
    mov r11, r15
    addi r11, 8
    ldn r1, r11
    addi r11, 8
    ldn r9, r11
    mov r11, r15
    addi r11, 40
    ldn r10, r11
    ldi64 r11, disk_command_checked
    call.l r11                ; R0=result, R7=TRANSFERRED

    ; The attachment can change after the pre-command generation check but
    ; before CMD acceptance.  Preserve the terminal result/count across a
    ; byte-serial post-command MEDIA_GEN read and reject that mixed-media
    ; chunk before accepting or advancing it.
    mov r1, r0
    mov r13, r7
    ldi64 r11, var_disk_base
    ldn r11, r11
    addi r11, 0x1A
    ldi64 r0, read_mmio_u32_le
    call.l r0
    mov r11, r15
    addi r11, 40
    ldn r10, r11
    cmp r7, r10
    lbrne disk_transfer_media_changed_after_command
    mov r0, r1
    mov r7, r13

    ; TRANSFERRED may never exceed the accepted controller chunk.
    mov r11, r15
    addi r11, 48
    ldn r12, r11
    cmp r7, r12
    lbrgt disk_transfer_internal

    mov r11, r15
    addi r11, 32
    ldn r13, r11
    add r13, r7
    str r11, r13
    cmpi r0, 0
    lbrne disk_transfer_mark_partial
    cmp r7, r12
    lbrne disk_transfer_internal

    ; Advance only after a fully successful chunk.
    mov r11, r15
    addi r11, 8
    ldn r1, r11
    add r1, r12
    str r11, r1
    addi r11, 8
    ldn r9, r11
    mov r7, r12
    lsli r7, 9
    add r9, r7
    str r11, r9
    addi r11, 8
    ldn r7, r11
    sub r7, r12
    str r11, r7
    lbr disk_transfer_next_chunk

disk_transfer_media_changed_after_command:
    ; Count sectors that the changed-media command confirms it affected, but
    ; never advance the public request onto the replacement attachment.
    mov r7, r13
    mov r11, r15
    addi r11, 48
    ldn r12, r11
    cmp r7, r12
    lbrgt disk_transfer_internal
    mov r11, r15
    addi r11, 32
    ldn r13, r11
    add r13, r7
    str r11, r13
    ldi r0, 0x0B
    andi r1, 0x80
    or r0, r1                 ; preserve uncertain controller-side effect
    lbr disk_transfer_mark_partial

disk_transfer_internal:
    ldi r0, 0x0E
disk_transfer_mark_partial:
    mov r11, r15
    addi r11, 32
    ldn r13, r11
    cmpi r13, 0
    breq disk_transfer_release
    ori r0, 0x80
    lbr disk_transfer_release

disk_transfer_success:
    ldi r0, 0
    lbr disk_transfer_release
disk_transfer_no_media:
    ldi r0, 0x01
    lbr disk_transfer_release
disk_transfer_unsupported:
    ldi r0, 0x02
    lbr disk_transfer_release
disk_transfer_invalid_count:
    ldi r0, 0x03
    lbr disk_transfer_release
disk_transfer_lba_range:
    ldi r0, 0x04
    lbr disk_transfer_release
disk_transfer_media_removed:
    ldi r0, 0x0B
    lbr disk_transfer_mark_partial

disk_transfer_release:
    ; Preserve status across the release helper.
    subi r15, 8
    str r15, r0
    ldi64 r11, disk_lock_release
    call.l r11
    ldn r0, r15
    addi r15, 8

disk_transfer_return_unlocked:
    mov r11, r15
    addi r11, 8
    ldn r1, r11
    addi r11, 8
    ldn r9, r11
    addi r11, 8
    ldn r12, r11
    addi r11, 8
    ldn r13, r11
    addi r15, 64
    ret.l

; disk_flush_checked_core: checked durability barrier using the same command
; submission/completion/result path as checked transfers.
;   R10 = caller generation, R8 = generation mode (0=snapshot, 1=bound),
;   R13 = the controller's MMIO base
;   Returns R0=status.
disk_flush_checked_core:
    subi r15, 16
    str r15, r10              ; +0 expected/snapshotted MEDIA_GEN
    mov r11, r15
    addi r11, 8
    str r11, r8               ; +8 generation mode
    ldi64 r11, disk_lock_acquire
    call.l r11
    cmpi r0, 0
    lbrne disk_flush_checked_return_unlocked
    ldi64 r11, var_disk_base
    str r11, r13
    ldi64 r11, var_disk_base
    ldn r11, r11
    addi r11, 0x01
    ld.b r7, r11
    andi r7, 0x80
    cmpi r7, 0
    breq disk_flush_checked_no_media
    ldi64 r11, var_disk_base
    ldn r11, r11
    addi r11, 0x1E
    ld.b r7, r11
    andi r7, 0x7C            ; FLUSH + PRECISE + COMPLETE + GEN + GUARD
    cmpi r7, 0x7C
    brne disk_flush_checked_unsupported
    ldi64 r11, var_disk_base
    ldn r11, r11
    addi r11, 0x1A
    ldi64 r0, read_mmio_u32_le
    call.l r0
    mov r11, r15
    addi r11, 8
    ldn r8, r11
    cmpi r8, 0
    breq disk_flush_checked_snapshot_generation
    ldn r10, r15
    cmp r7, r10
    brne disk_flush_checked_media_removed
    lbr disk_flush_checked_issue
disk_flush_checked_snapshot_generation:
    str r15, r7
disk_flush_checked_issue:
    ldi r0, 0xFF
    ldi r1, 0
    ldi r9, 0
    ldi r12, 0
    ldn r10, r15
    ldi64 r11, disk_command_checked
    call.l r11
    cmpi r0, 0
    brne disk_flush_checked_release
    cmpi r7, 0
    breq disk_flush_checked_release
    ldi r0, 0x0E             ; FLUSH can never transfer sectors
    lbr disk_flush_checked_release
disk_flush_checked_no_media:
    ldi r0, 0x01
    lbr disk_flush_checked_release
disk_flush_checked_unsupported:
    ldi r0, 0x02
    lbr disk_flush_checked_release
disk_flush_checked_media_removed:
    ldi r0, 0x0B
disk_flush_checked_release:
    str r15, r0
    ldi64 r11, disk_lock_release
    call.l r11
    ldn r0, r15
disk_flush_checked_return_unlocked:
    addi r15, 16
    ret.l

; Public checked block operations.
; DISK-READ-CHECKED ( dma lba count -- completed status )
w_disk_read_checked:
    ldn r12, r14
    mov r11, r14
    addi r11, 8
    ldn r1, r11
    addi r11, 8
    ldn r9, r11
    ldi r8, 0                 ; snapshot current generation under FS lock
    ldi r10, 0
    ldi r0, 0x01
    ldi64 r13, 0xFFFF_FF00_0000_0200
    ldi64 r11, disk_transfer_checked
    call.l r11
    addi r14, 8               ; three inputs become two outputs
    str r14, r0               ; TOS = status
    mov r11, r14
    addi r11, 8
    str r11, r13              ; NOS = completed
    ret.l

; DISK-WRITE-CHECKED ( dma lba count -- completed status )
w_disk_write_checked:
    ldn r12, r14
    mov r11, r14
    addi r11, 8
    ldn r1, r11
    addi r11, 8
    ldn r9, r11
    ldi r8, 0                 ; snapshot current generation under FS lock
    ldi r10, 0
    ldi r0, 0x02
    ldi64 r13, 0xFFFF_FF00_0000_0200
    ldi64 r11, disk_transfer_checked
    call.l r11
    addi r14, 8
    str r14, r0
    mov r11, r14
    addi r11, 8
    str r11, r13
    ret.l

; DISK-FLUSH-CHECKED ( -- status )
w_disk_flush_checked:
    ldi r8, 0                 ; snapshot current generation under FS lock
    ldi r10, 0
    ldi64 r13, 0xFFFF_FF00_0000_0200
    ldi64 r11, disk_flush_checked_core
    call.l r11
    subi r14, 8
    str r14, r0
    ret.l

; DISK-READ-GEN-CHECKED
;   ( dma lba count generation -- completed status )
w_disk_read_gen_checked:
    ldn r10, r14
    mov r11, r14
    addi r11, 8
    ldn r12, r11
    addi r11, 8
    ldn r1, r11
    addi r11, 8
    ldn r9, r11
    ldi r8, 1                 ; bind to the caller's generation
    ldi r0, 0x01
    ldi64 r13, 0xFFFF_FF00_0000_0200
    ldi64 r11, disk_transfer_checked
    call.l r11
    addi r14, 16              ; four inputs become two outputs
    str r14, r0               ; TOS = status
    mov r11, r14
    addi r11, 8
    str r11, r13              ; NOS = completed
    ret.l

; DISK-WRITE-GEN-CHECKED
;   ( dma lba count generation -- completed status )
w_disk_write_gen_checked:
    ldn r10, r14
    mov r11, r14
    addi r11, 8
    ldn r12, r11
    addi r11, 8
    ldn r1, r11
    addi r11, 8
    ldn r9, r11
    ldi r8, 1                 ; bind to the caller's generation
    ldi r0, 0x02
    ldi64 r13, 0xFFFF_FF00_0000_0200
    ldi64 r11, disk_transfer_checked
    call.l r11
    addi r14, 16
    str r14, r0
    mov r11, r14
    addi r11, 8
    str r11, r13
    ret.l

; DISK-FLUSH-GEN-CHECKED ( generation -- status )
w_disk_flush_gen_checked:
    ldn r10, r14
    ldi r8, 1                 ; bind to the caller's generation
    ldi64 r13, 0xFFFF_FF00_0000_0200
    ldi64 r11, disk_flush_checked_core
    call.l r11
    str r14, r0               ; replace generation with status
    ret.l

; Storage units.  Each is a controller of the one design, holding one disk:
;   unit 0  MMIO +0x0200  the boot disk, which the DISK-* words address
;   unit 1  MMIO +0x0280  the settings disk, its medium write-protected
;   unit 2  MMIO +0x0D00  the system disk, its medium write-protected
;   unit 3  MMIO +0x0D80  the user disk
; disk_unit_base and DISK-UNITS below are this list in code.  A unit the
; machine does not have reads as an empty slot: no medium, no capacity, no
; capabilities.

; disk_unit_base: R1 = unit.  Returns R13 = its controller's MMIO base, or 0.
disk_unit_base:
    cmpi r1, 0
    breq disk_unit_base_boot
    cmpi r1, 1
    breq disk_unit_base_settings
    cmpi r1, 2
    breq disk_unit_base_system
    cmpi r1, 3
    breq disk_unit_base_user
    ldi r13, 0
    ret.l
disk_unit_base_boot:
    ldi64 r13, 0xFFFF_FF00_0000_0200
    ret.l
disk_unit_base_settings:
    ldi64 r13, 0xFFFF_FF00_0000_0280
    ret.l
disk_unit_base_system:
    ldi64 r13, 0xFFFF_FF00_0000_0D00
    ret.l
disk_unit_base_user:
    ldi64 r13, 0xFFFF_FF00_0000_0D80
    ret.l

; DISK-UNITS ( -- n )  storage units this machine has
w_disk_units:
    ldi r1, 4
    subi r14, 8
    str r14, r1
    ret.l

; UNIT-DISK@ ( unit -- status )  the unit's STATUS register
w_unit_disk_status:
    ldn r1, r14
    ldi64 r11, disk_unit_base
    call.l r11
    ldi r1, 0
    cmpi r13, 0
    breq w_unit_disk_status_done
    mov r11, r13
    addi r11, 0x01
    ld.b r1, r11
w_unit_disk_status_done:
    str r14, r1
    ret.l

; UNIT-DISK-SECTORS ( unit -- count )  the unit's attached capacity (u32)
w_unit_disk_sectors:
    ldi r9, 0x11
    lbr w_unit_disk_u32

; UNIT-DISK-MEDIA-GEN ( unit -- generation )  the unit's attachment generation
w_unit_disk_media_gen:
    ldi r9, 0x1A
w_unit_disk_u32:
    ; R9 = the u32 register's offset
    ldn r1, r14
    ldi64 r11, disk_unit_base
    call.l r11
    ldi r7, 0
    cmpi r13, 0
    breq w_unit_disk_u32_done
    mov r11, r13
    add r11, r9
    ldi64 r0, read_mmio_u32_le
    call.l r0
w_unit_disk_u32_done:
    str r14, r7
    ret.l

; UNIT-DISK-CAPS ( unit -- caps )  the unit's controller capabilities
w_unit_disk_caps:
    ldn r1, r14
    ldi64 r11, disk_unit_base
    call.l r11
    ldi r1, 0
    cmpi r13, 0
    breq w_unit_disk_caps_done
    mov r11, r13
    addi r11, 0x1E
    ld.b r1, r11
w_unit_disk_caps_done:
    str r14, r1
    ret.l

; UNIT-DISK-READ-GEN-CHECKED
;   ( dma lba count generation unit -- completed status )
w_unit_disk_read_gen_checked:
    ldi r0, 0x01
    lbr w_unit_disk_transfer
; UNIT-DISK-WRITE-GEN-CHECKED
;   ( dma lba count generation unit -- completed status )
w_unit_disk_write_gen_checked:
    ldi r0, 0x02
w_unit_disk_transfer:
    ; R0 = command
    ldn r1, r14
    ldi64 r11, disk_unit_base
    call.l r11
    addi r14, 8               ; the unit is consumed
    cmpi r13, 0
    lbreq w_unit_disk_transfer_no_unit
    ldn r10, r14
    mov r11, r14
    addi r11, 8
    ldn r12, r11
    addi r11, 8
    ldn r1, r11
    addi r11, 8
    ldn r9, r11
    ldi r8, 1                 ; bind to the caller's generation
    ldi64 r11, disk_transfer_checked
    call.l r11
    addi r14, 16              ; four inputs become two outputs
    str r14, r0               ; TOS = status
    mov r11, r14
    addi r11, 8
    str r11, r13              ; NOS = completed
    ret.l
w_unit_disk_transfer_no_unit:
    addi r14, 16
    ldi r0, 0x01              ; NO_MEDIA
    str r14, r0
    mov r11, r14
    addi r11, 8
    ldi r0, 0
    str r11, r0
    ret.l

; UNIT-DISK-FLUSH-GEN-CHECKED ( generation unit -- status )
w_unit_disk_flush_gen_checked:
    ldn r1, r14
    ldi64 r11, disk_unit_base
    call.l r11
    addi r14, 8               ; the unit is consumed
    cmpi r13, 0
    breq w_unit_disk_flush_no_unit
    ldn r10, r14
    ldi r8, 1                 ; bind to the caller's generation
    ldi64 r11, disk_flush_checked_core
    call.l r11
    str r14, r0
    ret.l
w_unit_disk_flush_no_unit:
    ldi r0, 0x01              ; NO_MEDIA
    str r14, r0
    ret.l

; disk_read_sectors: BIOS MP64FS reader backed by the public checked core.
;   R1 = start sector, R9 = DMA destination, R12 = sector count
;   Returns R0=status and R13=confirmed sectors.  R1/R9 advance only over
;   confirmed data.  Callers must not inspect DMA bytes unless R0 is zero.
disk_read_sectors:
    ldi r8, 0                 ; BIOS filesystem reads snapshot generation
    ldi r10, 0
    ldi r0, 0x01
    ldi64 r13, 0xFFFF_FF00_0000_0200   ; the boot disk
    ldi64 r11, disk_transfer_checked
    call.l r11
    ret.l

; mp64fs_geometry: validate the single draft MP64FS geometry before using it.
;   R9 = address of the 512-byte superblock
;   Returns R0 = valid flag.
;   The advertised media size and every derived geometry field must agree.
;   Clobbers: R7, R10, R11, R13
mp64fs_geometry:
    ldi r0, 0

    ; Magic and the one accepted format marker.
    ld.w r1, r9
    ldi64 r7, 0x3436504D       ; "MP64" as a little-endian u32
    cmp r1, r7
    lbrne mp64fs_geometry_bad
    mov r11, r9
    addi r11, 4
    ld.h r1, r11
    cmpi r1, 1
    lbrne mp64fs_geometry_bad

    ; Total sectors must be supported and exactly match the attached media.
    addi r11, 2                ; total sectors at +6
    ld.w r13, r11
    ldi r7, 14
    cmp r13, r7
    lbrle mp64fs_geometry_bad
    ldi64 r7, 65536
    cmp r13, r7
    lbrgt mp64fs_geometry_bad
    ldi64 r11, 0xFFFF_FF00_0000_0211
    ldi64 r0, read_mmio_u32_le
    call.l r0
    ldi r0, 0                  ; preserve geometry's default invalid result
    cmp r13, r7
    lbrne mp64fs_geometry_bad

    ; The bitmap always begins at sector 1.  Apply count=ceil(total/4096)
    ; uniformly through the marker-1 maximum of 16 bitmap sectors, then
    ; derive every following start from that count.
    mov r11, r9
    addi r11, 10
    ld.h r1, r11
    cmpi r1, 1
    lbrne mp64fs_geometry_bad
    addi r11, 2
    ld.h r12, r11             ; bitmap sector count
    mov r10, r13
    ldi64 r7, 4095
    add r10, r7
    lsri r10, 12              ; expected bitmap count
    cmp r12, r10
    lbrne mp64fs_geometry_bad
    inc r10                   ; expected directory start
    mov r7, r10
    addi r7, 12               ; expected data start

mp64fs_geometry_tail:
    ; Directory start/count, data start, and entry layout are canonical.
    addi r11, 2               ; directory start at +14
    ld.h r1, r11
    cmp r1, r10
    lbrne mp64fs_geometry_bad
    addi r11, 2
    ld.h r12, r11             ; directory sectors at +16
    cmpi r12, 12
    lbrne mp64fs_geometry_bad
    addi r11, 2
    ld.h r10, r11             ; data start at +18
    cmp r10, r7
    lbrne mp64fs_geometry_bad
    ldi64 r1, var_mp64fs_data_start
    st.h r1, r10
    cmp r13, r7               ; data start must be inside the media
    lbrle mp64fs_geometry_bad
    addi r11, 2
    ld.b r10, r11             ; maximum files at +20
    ldi r7, 128               ; CMPI sign-extends its 8-bit immediate
    cmp r10, r7
    lbrne mp64fs_geometry_bad
    inc r11
    ld.b r10, r11             ; directory entry size at +21
    cmpi r10, 48
    lbrne mp64fs_geometry_bad

    ; Retain only the bounds needed after the superblock buffer is reused.
    ldi64 r10, var_mp64fs_total
    st.w r10, r13
    ldi r0, 1
mp64fs_geometry_bad:
    ret.l

; mp64fs_read_metadata: read the accepted bitmap and directory.
;   R9 = metadata buffer.  The 6144-byte directory begins there and the
;   at-most-8192-byte bitmap follows it, so both remain live for validation.
mp64fs_read_metadata:
    ldi64 r11, var_mp64fs_dir_buf
    str r11, r9
    mov r10, r9
    ldi64 r7, 6144
    add r10, r7
    ldi64 r11, var_mp64fs_bmap_buf
    str r11, r10

    ; The canonical starts/counts are still live in the superblock buffer.
    mov r11, r9
    addi r11, 10
    ld.h r1, r11
    addi r11, 2
    ld.h r12, r11
    mov r9, r10
    ldi64 r11, disk_read_sectors
    call.l r11
    cmpi r0, 0
    brne mp64fs_read_metadata_bad

    ldi64 r11, var_mp64fs_dir_buf
    ldn r9, r11
    mov r11, r9
    addi r11, 14
    ld.h r1, r11
    addi r11, 2
    ld.h r12, r11
    ldi64 r11, disk_read_sectors
    call.l r11
    cmpi r0, 0
    brne mp64fs_read_metadata_bad
    ldi64 r11, var_mp64fs_dir_buf
    ldn r9, r11
    ldi r0, 1
    ret.l
mp64fs_read_metadata_bad:
    ldi r0, 0
    ret.l

; mp64fs_metadata_allocated: every reserved metadata sector must be marked
; allocated before the directory or its extents can be trusted.
mp64fs_metadata_allocated:
    ldi r1, 0
mp64fs_metadata_allocated_loop:
    ldi64 r11, var_mp64fs_data_start
    ld.h r7, r11
    cmp r1, r7
    breq mp64fs_metadata_allocated_good
    mov r7, r1
    lsri r7, 3
    ldi64 r11, var_mp64fs_bmap_buf
    ldn r10, r11
    add r7, r10
    ld.b r11, r7
    mov r7, r1
    andi r7, 7
    ldi r10, 1
    shl r10, r7
    and r11, r10
    cmpi r11, 0
    breq mp64fs_metadata_allocated_bad
    inc r1
    lbr mp64fs_metadata_allocated_loop
mp64fs_metadata_allocated_good:
    ldi r0, 1
    ret.l
mp64fs_metadata_allocated_bad:
    ldi r0, 0
    ret.l

; mp64fs_run_allocated: validate one non-empty extent.
;   R1 = start sector, R12 = count.  Returns R0 = valid flag.
;   Bounds use count <= total-start, avoiding addition overflow.
mp64fs_run_allocated:
    ldi r0, 0
    cmpi r12, 0
    lbreq mp64fs_run_allocated_bad
    ldi64 r11, var_mp64fs_data_start
    ld.h r7, r11
    cmp r7, r1
    lbrgt mp64fs_run_allocated_bad
    ldi64 r11, var_mp64fs_total
    ld.w r13, r11
    cmp r13, r1
    lbrle mp64fs_run_allocated_bad
    sub r13, r1
    cmp r12, r13
    lbrgt mp64fs_run_allocated_bad
    ldi64 r11, var_mp64fs_bmap_buf
    ldn r10, r11
mp64fs_run_allocated_loop:
    mov r7, r1
    lsri r7, 3
    add r7, r10
    ld.b r11, r7
    mov r7, r1
    andi r7, 7
    ldi r13, 1
    shl r13, r7
    and r11, r13
    cmpi r11, 0
    lbreq mp64fs_run_allocated_bad
    inc r1
    dec r12
    cmpi r12, 0
    lbrne mp64fs_run_allocated_loop
    ldi r0, 1
mp64fs_run_allocated_bad:
    ret.l

; mp64fs_entry_valid: validate an occupied directory entry against the
; accepted geometry, allocation bitmap, and parent directory table.
;   R13 = entry address.  Returns R0 = valid flag and preserves R13.
mp64fs_entry_valid:
    ldi64 r11, var_mp64fs_entry
    str r11, r13

    ; Parent is root or an occupied directory slot.
    mov r11, r13
    addi r11, 34
    ld.b r7, r11
    ldi r10, 255
    cmp r7, r10
    breq mp64fs_entry_parent_ok
    cmpi r7, 127
    lbrgt mp64fs_entry_bad
    mov r10, r7
    lsli r10, 5
    mov r11, r7
    lsli r11, 4
    add r10, r11
    ldi64 r11, var_mp64fs_dir_buf
    ldn r11, r11
    add r10, r11
    ld.b r7, r10
    cmpi r7, 0
    lbreq mp64fs_entry_bad
    addi r10, 32
    ld.b r7, r10
    cmpi r7, 8
    lbrne mp64fs_entry_bad

mp64fs_entry_parent_ok:
    ldi64 r11, var_mp64fs_entry
    ldn r13, r11
    mov r11, r13
    addi r11, 32
    ld.b r7, r11
    cmpi r7, 0
    lbreq mp64fs_entry_bad
    cmpi r7, 10
    lbrgt mp64fs_entry_bad
    cmpi r7, 8
    lbreq mp64fs_entry_directory

    ; Every non-directory has a non-empty primary extent.
    mov r11, r13
    addi r11, 24
    ld.h r1, r11
    addi r11, 2
    ld.h r12, r11
    ldi64 r10, var_mp64fs_primary_count
    st.h r10, r12
    ldi64 r11, mp64fs_run_allocated
    call.l r11
    cmpi r0, 0
    lbreq mp64fs_entry_bad

    ; Secondary start/count are both zero or both nonzero.
    ldi64 r11, var_mp64fs_entry
    ldn r13, r11
    mov r11, r13
    addi r11, 44
    ld.h r1, r11
    addi r11, 2
    ld.h r12, r11
    ldi64 r10, var_mp64fs_secondary_count
    st.h r10, r12
    cmpi r12, 0
    brne mp64fs_entry_secondary_present
    cmpi r1, 0
    lbrne mp64fs_entry_bad
    lbr mp64fs_entry_used
mp64fs_entry_secondary_present:
    cmpi r1, 0
    lbreq mp64fs_entry_bad
    ldi64 r11, mp64fs_run_allocated
    call.l r11
    cmpi r0, 0
    lbreq mp64fs_entry_bad

mp64fs_entry_used:
    ldi64 r11, var_mp64fs_entry
    ldn r13, r11
    mov r11, r13
    addi r11, 28
    ld.w r1, r11
    ldi64 r11, var_mp64fs_primary_count
    ld.h r7, r11
    ldi64 r11, var_mp64fs_secondary_count
    ld.h r10, r11
    add r7, r10
    lsli r7, 9
    cmp r1, r7
    lbrgt mp64fs_entry_bad
    lbr mp64fs_entry_good

mp64fs_entry_directory:
    ; Directories never own data extents or bytes.
    mov r11, r13
    addi r11, 24
    ld.h r1, r11
    addi r11, 2
    ld.h r7, r11
    or r1, r7
    addi r11, 2
    ld.w r7, r11
    or r1, r7
    addi r11, 16
    ld.h r7, r11
    or r1, r7
    addi r11, 2
    ld.h r7, r11
    or r1, r7
    cmpi r1, 0
    lbrne mp64fs_entry_bad

mp64fs_entry_good:
    ldi r0, 1
    ldi64 r11, var_mp64fs_entry
    ldn r13, r11
    ret.l
mp64fs_entry_bad:
    ldi r0, 0
    ldi64 r11, var_mp64fs_entry
    ldn r13, r11
    ret.l

; mp64fs_directory_valid: reject the complete table before any entry is used.
mp64fs_directory_valid:
    ldi r1, 0
    ldi64 r11, var_mp64fs_scan_index
    st.h r11, r1
mp64fs_directory_valid_loop:
    ldi64 r11, var_mp64fs_scan_index
    ld.h r1, r11
    cmpi r1, 127
    lbrgt mp64fs_directory_valid_good
    mov r13, r1
    lsli r13, 5
    mov r10, r1
    lsli r10, 4
    add r13, r10
    ldi64 r11, var_mp64fs_dir_buf
    ldn r10, r11
    add r13, r10
    ld.b r7, r13
    cmpi r7, 0
    breq mp64fs_directory_valid_next
    ldi64 r11, mp64fs_entry_valid
    call.l r11
    cmpi r0, 0
    lbreq mp64fs_directory_valid_bad
mp64fs_directory_valid_next:
    ldi64 r11, var_mp64fs_scan_index
    ld.h r1, r11
    inc r1
    st.h r11, r1
    lbr mp64fs_directory_valid_loop
mp64fs_directory_valid_good:
    ldi r0, 1
    ret.l
mp64fs_directory_valid_bad:
    ldi r0, 0
    ret.l

; mp64fs_validate_at: read and validate the attached MP64FS into one buffer.
;   R9 = metadata buffer.  Returns R0 = valid flag.
;   The buffer pointer is retained in var_mp64fs_dir_buf because the DMA
;   helper advances R9 past each transfer.
mp64fs_validate_at:
    ; A mount is several checked requests.  Retain the attachment generation
    ; so equally-sized media cannot be swapped between superblock, bitmap,
    ; and directory reads and then published as one mixed filesystem.
    ldi64 r11, 0xFFFF_FF00_0000_021A
    ldi64 r0, read_mmio_u32_le
    call.l r0
    ldi64 r11, var_mp64fs_media_gen
    st.w r11, r7

    ; Validation keeps the 6144-byte directory and at-most-8192-byte bitmap
    ; live together.  Reject a buffer without room for that complete span
    ; below the deepest checked-I/O call frame before issuing any DMA.
    mov r10, r15
    subi r10, 64
    subi r10, 64
    cmp r9, r10
    lbrgt mp64fs_validate_at_bad
    sub r10, r9
    ldi64 r11, 14336
    cmp r11, r10
    lbrgt mp64fs_validate_at_bad

    ldi64 r11, var_mp64fs_dir_buf
    str r11, r9
    ldi r1, 0
    ldi r12, 1
    ldi64 r11, disk_read_sectors
    call.l r11
    cmpi r0, 0
    lbrne mp64fs_validate_at_bad
    ldi64 r11, var_mp64fs_dir_buf
    ldn r9, r11
    ldi64 r11, mp64fs_geometry
    call.l r11
    cmpi r0, 0
    lbreq mp64fs_validate_at_bad
    ldi64 r11, var_mp64fs_dir_buf
    ldn r9, r11
    ldi64 r11, mp64fs_read_metadata
    call.l r11
    cmpi r0, 0
    lbreq mp64fs_validate_at_bad
    ldi64 r11, mp64fs_metadata_allocated
    call.l r11
    cmpi r0, 0
    lbreq mp64fs_validate_at_bad
    ldi64 r11, mp64fs_directory_valid
    call.l r11
    cmpi r0, 0
    lbreq mp64fs_validate_at_bad
    ldi64 r11, 0xFFFF_FF00_0000_021A
    ldi64 r0, read_mmio_u32_le
    call.l r0
    ldi64 r11, var_mp64fs_media_gen
    ld.w r10, r11
    cmp r7, r10
    lbrne mp64fs_validate_at_bad
    ldi r0, 1
    ret.l
mp64fs_validate_at_bad:
    ldi r0, 0
    ret.l

; ---------------------------------------------------------------------
;  The identity of what booted
; ---------------------------------------------------------------------
; BOOT-ID is one cell that differs when this BIOS's code differs or when the
; first file FSLOAD loaded since reset differs: for a boot from disk, that
; file is KDOS.  A module's token file holds the BOOT-ID of the system it
; was built for, and KDOS uses the file only where this word gives the same
; cell (docs/token-modules-proposal-2026-11-11.md).
;
; The cell is a hash of the bytes below the BIOS's first variable, which
; are its code and its dictionary and never change while it runs, followed
; by the file's bytes.  The messages lie beyond the variables and are not
; part of it.  Each eight bytes X, and then each byte left over,
; is taken in as  h = (h XOR x) * K,  h = h XOR (h >> 32).  A result of
; zero becomes one, so that zero can mean that the hash is not yet known.
; shared/boot_identity.py computes the same cell for the hosted simulator
; and for the tools that build images.

; boot_identity_fold: R1 = the hash so far, R9 = address, R12 = bytes.
; Returns R1; uses R7, R9, R10, R12, R13.
boot_identity_fold:
    ldi64 r13, 0x9E3779B97F4A7C15
    ldi r10, 32
bid_fold_cells:
    cmpi r12, 8
    brcc bid_fold_bytes       ; fewer than eight left
    ldn r7, r9
    xor r1, r7
    mul r1, r13
    mov r7, r1
    shr r7, r10
    xor r1, r7
    addi r9, 8
    subi r12, 8
    br bid_fold_cells
bid_fold_bytes:
    cmpi r12, 0
    breq bid_fold_done
    ld.b r7, r9
    xor r1, r7
    mul r1, r13
    mov r7, r1
    shr r7, r10
    xor r1, r7
    inc r9
    dec r12
    br bid_fold_bytes
bid_fold_done:
    ret.l

; boot_identity_bios: R1 = the hash of this BIOS's code and dictionary.
boot_identity_bios:
    ldi r1, 0
    ldi r9, 0
    ldi64 r12, var_state
    ldi64 r11, boot_identity_fold
    call.l r11
    ret.l

; boot_identity_finish: store R1, never zero, as the boot's identity.
boot_identity_finish:
    cmpi r1, 0
    brne bid_finish_store
    ldi r1, 1
bid_finish_store:
    ldi64 r11, var_boot_id
    str r11, r1
    ret.l

; BOOT-ID ( -- u )  The identity of what booted.  Asked before any file
; was loaded, it is the BIOS's own, and stays that until the next reset.
w_boot_id:
    ldi64 r11, var_boot_id
    ldn r1, r11
    cmpi r1, 0
    brne w_boot_id_push
    ldi r7, 1
    ldi64 r11, var_boot_file_seen
    str r11, r7
    ldi64 r11, boot_identity_bios
    call.l r11
    ldi64 r11, boot_identity_finish
    call.l r11
w_boot_id_push:
    subi r14, 8
    str r14, r1
    ret.l

; FSLOAD ( "name" -- )  Load a file from MP64FS and EVALUATE its contents.
;
; Parses the next word as a filename, reads the MP64FS directory from
; the attached storage device, locates the file, reads its data sectors
; into a RAM buffer at R2/2, then walks through the content line-by-line
; calling EVALUATE on each line.
;
; Buffer location: R2/2 (initial DSP position).  The data stack grows
; downward from R2/2 and the buffer extends upward, so they do not
; conflict during normal operation.
;
; RSP frame during evaluate loop:
;   [RSP+0]  cur_ptr     — pointer to next unprocessed byte
;   [RSP+8]  remaining   — bytes left to process
;   [RSP+16] caller return address (from trampoline call.l)

w_fsload:
    ; ---- Parse filename from input stream ----
    ldi64 r11, parse_word
    call.l r11
    ; R9 = word address (in TIB), R12 = length
    cmpi r12, 0
    lbreq w_fsload_no_name

    ; Save parsed name on RSP  [RSP+0]=name_len, [RSP+8]=name_addr
    subi r15, 8
    str r15, r9               ; name_addr
    subi r15, 8
    str r15, r12              ; name_len

    ; ---- Check disk present ----
    ldi64 r11, 0xFFFF_FF00_0000_0201
    ld.b r1, r11
    andi r1, 0x80
    lbreq w_fsload_no_disk

    ; ---- Read and validate the MP64FS superblock ----
    mov r9, r2
    lsri r9, 1                ; buffer = R2 / 2
    subi r15, 8
    str r15, r9               ; [RSP+0]=buf_addr
    ldi64 r11, mp64fs_validate_at
    call.l r11
    cmpi r0, 0
    lbreq w_fsload_bad_dir

    ; ---- Scan 128 directory entries for name match ----
    ldn r9, r15               ; buf_addr
    ldi r0, 0                 ; entry index

w_fsload_scan:
    cmpi r0, 127
    lbrgt w_fsload_not_found  ; >= 128 entries scanned

    ; entry_addr = buf + index * 48
    mov r13, r0
    lsli r13, 5               ; * 32
    mov r10, r0
    lsli r10, 4               ; * 16
    add r13, r10              ; * 48
    add r13, r9               ; R13 = entry address

    ; Skip empty entries (first byte = 0)
    ld.b r7, r13
    cmpi r7, 0
    breq w_fsload_next

    ; Compare parsed name with directory entry name (up to 24 bytes)
    ; R13 = entry name, name_addr at [RSP+16], name_len at [RSP+8]
    mov r11, r15
    addi r11, 8
    ldn r12, r11              ; name_len
    addi r11, 8
    ldn r7, r11               ; name_addr
    ldi r1, 0                 ; byte index
w_fsload_cmp:
    cmp r1, r12
    breq w_fsload_cmp_tail
    ; Compare entry_name[i] with parsed_name[i]
    mov r11, r13
    add r11, r1
    ld.b r11, r11             ; entry char
    mov r10, r7
    add r10, r1
    ld.b r10, r10             ; name char
    cmp r11, r10
    brne w_fsload_next
    inc r1
    br w_fsload_cmp

w_fsload_cmp_tail:
    ; Matched all name_len bytes — verify remaining entry name bytes are 0
    cmpi r1, 23
    brgt w_fsload_found
    mov r11, r13
    add r11, r1
    ld.b r11, r11
    cmpi r11, 0
    brne w_fsload_next
    inc r1
    br w_fsload_cmp_tail

w_fsload_next:
    ldn r9, r15               ; reload buf_addr
    inc r0
    lbr w_fsload_scan

w_fsload_found:
    ; R13 = matching directory entry address
    ; Extract start_sector (u16 LE at +24)
    mov r11, r13
    addi r11, 24
    ld.b r1, r11              ; lo
    inc r11
    ld.b r7, r11              ; hi
    lsli r7, 8
    or r1, r7                 ; R1 = start_sector

    ; Extract sector_count (u16 LE at +26)
    inc r11
    ld.b r12, r11             ; lo
    inc r11
    ld.b r7, r11              ; hi
    lsli r7, 8
    or r12, r7                ; R12 = sector_count
    ldi64 r10, var_mp64fs_primary_count
    st.h r10, r12

    ; Retain the validated secondary extent for a contiguous second DMA.
    mov r11, r13
    addi r11, 44
    ld.h r7, r11
    ldi64 r10, var_mp64fs_secondary_start
    st.h r10, r7
    addi r11, 2
    ld.h r7, r11
    ldi64 r10, var_mp64fs_secondary_count
    st.h r10, r7

    ; Extract used_bytes (u32 LE at +28)
    mov r11, r13
    addi r11, 28
    ld.b r13, r11             ; byte 0
    inc r11
    ld.b r7, r11              ; byte 1
    lsli r7, 8
    or r13, r7
    inc r11
    ld.b r7, r11              ; byte 2
    lsli r7, 8
    lsli r7, 8
    or r13, r7
    inc r11
    ld.b r7, r11              ; byte 3
    lsli r7, 8
    lsli r7, 8
    lsli r7, 8
    or r13, r7                ; R13 = used_bytes

    ; Clean up name/buf RSP frame (3 slots).
    addi r15, 24

    ; The two extents are read contiguously from R2/2.  Bound the complete
    ; sector-rounded DMA footprint below R15 - 256 (128B FSLOAD frame headroom
    ; plus 128B STACK_RESERVE), below Core 0's RS zone when workers exist, and
    ; below every active worker core's live stack zone before issuing either
    ; transfer.
    ldi64 r10, var_mp64fs_primary_count
    ld.h r12, r10
    ldi64 r10, var_mp64fs_secondary_count
    ld.h r7, r10
    add r12, r7
    mov r7, r15
    subi r7, 127
    subi r7, 127
    subi r7, 2
    ldi64 r10, 0xFFFF_FF00_0000_0348  ; SysInfo NUM_FULL
    ldn r0, r10
    cmpi r0, 1
    brle .fsload_cap_ready
    mov r11, r2
    ldi64 r10, 0x10000
    sub r11, r10                      ; R2 - 64 KiB (Core 0 RS zone floor)
    cmp r7, r11
    brle .fsload_check_workers
    mov r7, r11
.fsload_check_workers:
    ldi r9, 1
.fsload_worker_loop:
    cmp r9, r0
    brcs .fsload_cap_ready
    mov r11, r9
    lsli r11, 3
    ldi64 r10, worker_xt_table
    add r10, r11
    ldn r11, r10
    cmpi r11, 0
    breq .fsload_worker_next
    mov r11, r9
    addi r11, 1                       ; c + 1
    lsli r11, 8
    lsli r11, 8                       ; (c + 1) * 64 KiB
    mov r10, r2
    cmp r10, r11
    brcc .fsload_worker_zero
    sub r10, r11                      ; worker c zone bottom
    cmp r7, r10
    brle .fsload_worker_next
    mov r7, r10
    br .fsload_worker_next
.fsload_worker_zero:
    ldi r7, 0
.fsload_worker_next:
    inc r9
    br .fsload_worker_loop
.fsload_cap_ready:
    mov r9, r2
    lsri r9, 1
    cmp r7, r9
    lbrle w_fsload_too_large
    sub r7, r9
    lsri r7, 9
    cmp r12, r7
    lbrgt w_fsload_too_large

    ; Raise foreground RS_FLOOR to at least buffer_end + STACK_RESERVE before
    ; DMA and save the previous floor on RSP so nested loads unwind in order.
    mov r7, r12
    lsli r7, 9                        ; total_sectors * 512
    add r7, r9                        ; buffer_end
    addi r7, 64
    addi r7, 64                       ; buffer_end + 128
    ldi64 r10, var_fg_rs_floor
    ldn r0, r10                       ; old_floor
    subi r15, 8
    str r15, r0                       ; [RSP] = old_floor
    cmp r7, r0
    brle .fsload_rs_floor_set
    str r10, r7
    csrr r0, 0x20
    cmpi r0, 0
    brne .fsload_rs_floor_set
    ldi64 r10, var_task_active
    ldn r0, r10
    cmpi r0, 0
    brne .fsload_rs_floor_set
    mov r0, r7
    csrw 0x29, r0
.fsload_rs_floor_set:

    ; ---- Read file data into buffer at R2/2 ----
    ; R1 = start_sector, R12 = sector_count, R13 = used_bytes
    mov r9, r2
    lsri r9, 1                ; buffer = R2 / 2
    ; Save loop state on RSP
    subi r15, 8
    str r15, r13              ; [RSP+0] = remaining (used_bytes)
    subi r15, 8
    str r15, r9               ; [RSP+0] = cur_ptr (buffer start)
    ; Do the disk read
    ldi64 r10, var_mp64fs_primary_count
    ld.h r12, r10
    ldi64 r11, disk_read_sectors
    call.l r11
    cmpi r0, 0
    lbrne w_fsload_data_io_error

    ; A fragmented file's validated second extent follows the primary in RAM.
    ; disk_read_sectors leaves R9 immediately after the primary transfer.
    ldi64 r11, var_mp64fs_secondary_count
    ld.h r12, r11
    cmpi r12, 0
    breq w_fsload_data_ready
    ldi64 r11, var_mp64fs_secondary_start
    ld.h r1, r11
    ldi64 r11, disk_read_sectors
    call.l r11
    cmpi r0, 0
    lbrne w_fsload_data_io_error
w_fsload_data_ready:

    ; The first file loaded since reset gives the boot its identity,
    ; together with this BIOS's own code.
    ldi64 r11, var_boot_file_seen
    ldn r7, r11
    cmpi r7, 0
    lbrne w_fsload_identity_done
    ldi r7, 1
    str r11, r7
    ldi64 r11, boot_identity_bios
    call.l r11
    ldn r9, r15               ; the file's first byte
    mov r11, r15
    addi r11, 8
    ldn r12, r11              ; its bytes
    ldi64 r11, boot_identity_fold
    call.l r11
    ldi64 r11, boot_identity_finish
    call.l r11
w_fsload_identity_done:

    ; Initialize FSLOAD line counter
    ldi r1, 0
    ldi64 r11, var_fsload_line
    str r11, r1

    ; ---- Evaluate line by line ----
w_fsload_line_loop:
    ; Increment line counter
    ldi64 r11, var_fsload_line
    ldn r1, r11
    inc r1
    str r11, r1
    ; Mirror the one-based source line into checked-evaluator context.
    ldi64 r11, var_eval_line
    str r11, r1

    ; Load state from RSP
    ldn r9, r15               ; cur_ptr
    mov r11, r15
    addi r11, 8
    ldn r13, r11              ; remaining

    ; Done?
    cmpi r13, 0
    lbreq w_fsload_done

    ; Scan for LF (0x0A)
    ldi r12, 0                ; line length
w_fsload_find_lf:
    cmp r12, r13
    breq w_fsload_last_chunk
    mov r11, r9
    add r11, r12
    ld.b r7, r11
    cmpi r7, 0x0A
    breq w_fsload_got_line
    inc r12
    br w_fsload_find_lf

w_fsload_last_chunk:
    ; End of data without trailing LF — treat remainder as last line
    br w_fsload_eval_line

w_fsload_got_line:
    ; R12 = line length (not including LF)
    ; Strip trailing CR if present
    cmpi r12, 0
    breq w_fsload_empty_line
    mov r11, r9
    add r11, r12
    dec r11
    ld.b r7, r11
    cmpi r7, 0x0D
    brne w_fsload_eval_line
    dec r12
    br w_fsload_eval_line

w_fsload_empty_line:
    ; Advance past LF, continue
    inc r9
    dec r13
    str r15, r9
    mov r11, r15
    addi r11, 8
    str r11, r13
    lbr w_fsload_line_loop

w_fsload_eval_line:
    ; R9 = line start, R12 = line length, R13 = total remaining
    ; Skip blank lines (length 0)
    cmpi r12, 0
    breq w_fsload_advance

    ; Compute updated state BEFORE calling evaluate
    ; new_cur_ptr = r9 + r12
    mov r0, r9
    add r0, r12               ; points to LF (or end)
    ; new_remaining = r13 - r12
    mov r7, r13
    sub r7, r12

    ; Skip past LF if present
    cmpi r7, 0
    breq w_fsload_update_state
    ; There are more bytes — skip the LF
    inc r0
    dec r7

w_fsload_update_state:
    ; Write updated state to RSP
    str r15, r0               ; new cur_ptr
    mov r11, r15
    addi r11, 8
    str r11, r7               ; new remaining

    ; Push ( addr len ) for EVALUATE
    subi r14, 8
    str r14, r9               ; line address
    subi r14, 8
    str r14, r12              ; line length

    ; Call EVALUATE
    ldi64 r11, w_evaluate
    call.l r11

    lbr w_fsload_line_loop

w_fsload_advance:
    ; Blank line after CR/LF stripping — advance past LF
    mov r0, r9
    add r0, r12
    mov r7, r13
    sub r7, r12
    cmpi r7, 0
    breq w_fsload_advance_done
    inc r0
    dec r7
w_fsload_advance_done:
    str r15, r0
    mov r11, r15
    addi r11, 8
    str r11, r7
    lbr w_fsload_line_loop

w_fsload_done:
    ; Clear FSLOAD line counter
    ldi r1, 0
    ldi64 r11, var_fsload_line
    str r11, r1
    ; Clean up RSP (cur_ptr + remaining) and restore foreground RS_FLOOR
    addi r15, 16
    ldn r0, r15
    addi r15, 8
    ldi64 r11, var_fg_rs_floor
    str r11, r0
    csrr r7, 0x20
    cmpi r7, 0
    brne .fsload_done_ret
    ldi64 r11, var_task_active
    ldn r7, r11
    cmpi r7, 0
    brne .fsload_done_ret
    csrw 0x29, r0
.fsload_done_ret:
    ret.l

w_fsload_no_name:
    ldi64 r10, str_no_name
    ldi64 r11, print_str
    call.l r11
    ret.l

w_fsload_no_disk:
    ; Clean up name frame
    addi r15, 16
    ldi64 r10, str_fsload_no_disk
    ldi64 r11, print_str
    call.l r11
    ret.l

w_fsload_not_found:
    ; Clean up name + buf frame
    addi r15, 24
    ; Print the filename
    ldi64 r10, str_fsload_err
    ldi64 r11, print_str
    call.l r11
    ret.l

w_fsload_bad_dir:
    ; Clean up name + buf frame
    addi r15, 24
    ldi64 r10, str_fsload_bad_dir
    ldi64 r11, print_str
    call.l r11
    ret.l

w_fsload_too_large:
    ldi64 r10, str_fsload_too_large
    ldi64 r11, print_str
    call.l r11
    ret.l

w_fsload_data_io_error:
    ; cur_ptr, remaining, and saved old_floor are the live FSLOAD RSP cells.
    addi r15, 16
    ldn r0, r15
    addi r15, 8
    ldi64 r11, var_fg_rs_floor
    str r11, r0
    csrr r7, 0x20
    cmpi r7, 0
    brne .fsload_io_err_msg
    ldi64 r11, var_task_active
    ldn r7, r11
    cmpi r7, 0
    brne .fsload_io_err_msg
    csrw 0x29, r0
.fsload_io_err_msg:
    ldi64 r10, str_fsload_io_error
    ldi64 r11, print_str
    call.l r11
    ret.l

; =====================================================================
;  Timer Control Words
; =====================================================================

; TIMER! ( compare -- )  set the 32-bit compare-match register
w_timer_store:
    ldn r1, r14
    addi r14, 8
    ldi64 r11, 0xFFFF_FF00_0000_0104   ; COMPARE_LO
    st.w r11, r1                        ; write 32 bits LE
    ret.l

; TIMER-CTRL! ( ctrl -- )  write timer CONTROL register
;   bit 0: enable, bit 1: compare-match IRQ enable, bit 2: auto-reload
w_timer_ctrl_store:
    ldn r1, r14
    addi r14, 8
    ldi64 r11, 0xFFFF_FF00_0000_0108   ; CONTROL
    st.b r11, r1
    ret.l

; TIMER-ACK ( -- )  acknowledge timer interrupt (write-1-to-clear STATUS)
w_timer_ack:
    ldi64 r11, 0xFFFF_FF00_0000_0109   ; STATUS
    ldi r1, 0x01
    st.b r11, r1
    ret.l

; =====================================================================
;  RTC (Real-Time Clock / System Clock) Words
; =====================================================================

; MS@ ( -- ms-u64 )
;   Read 64-bit monotonic uptime in milliseconds.
;   Reading byte 0 latches the full 64-bit value.
;   Uses ONLY scratch registers: R0 (byte), R1 (accum), R9 (shift), R11 (addr).
w_ms_fetch:
    ldi64 r11, 0xFFFF_FF00_0000_0B00   ; RTC UPTIME (+0)
    ld.b r1, r11                        ; byte 0 → R1 (triggers latch)
    addi r11, 1
    ld.b r0, r11                        ; byte 1
    lsli r0, 8
    or r1, r0
    addi r11, 1
    ld.b r0, r11                        ; byte 2
    lsli r0, 8
    lsli r0, 8
    or r1, r0
    addi r11, 1
    ld.b r0, r11                        ; byte 3
    ldi r9, 24
    shl r0, r9
    or r1, r0
    addi r11, 1
    ld.b r0, r11                        ; byte 4
    ldi64 r9, 32
    shl r0, r9
    or r1, r0
    addi r11, 1
    ld.b r0, r11                        ; byte 5
    ldi64 r9, 40
    shl r0, r9
    or r1, r0
    addi r11, 1
    ld.b r0, r11                        ; byte 6
    ldi64 r9, 48
    shl r0, r9
    or r1, r0
    addi r11, 1
    ld.b r0, r11                        ; byte 7
    ldi64 r9, 56
    shl r0, r9
    or r1, r0
    ; Push result
    subi r14, 8
    str r14, r1
    ret.l

; IDLE-UNTIL ( deadline-ms -- )
;   Sleep this core until input, an interrupt, or MS@ reaching the deadline.
;   It returns at once when the deadline has passed, and it may return early,
;   so callers re-check their events.
w_idle_until:
    ldn r1, r14
    addi r14, 8
    cmpi r1, 0
    breq .wiu_done              ; 0 has passed (WAKE_MS 0 means no deadline)
    ldi64 r11, idle_until
    call.l r11
.wiu_done:
    ret.l

; IDLE-MS ( ms -- )
;   IDLE-UNTIL at MS@ + ms, saturating.  0 returns at once.
w_idle_ms:
    ldn r1, r14
    cmpi r1, 0
    breq .wim_none
    ldi64 r11, w_ms_fetch
    call.l r11                  ; ( ms now )
    ldn r1, r14
    addi r14, 8
    ldn r0, r14
    add r0, r1                  ; deadline
    cmp r0, r1
    brcc .wim_saturate          ; wrapped past 2^64
    br .wim_store
.wim_saturate:
    ldi64 r0, 0xFFFF_FFFF_FFFF_FFFF
.wim_store:
    str r14, r0
    lbr w_idle_until
.wim_none:
    addi r14, 8
    ret.l

; EPOCH@ ( -- epoch-ms-u64 )
;   Read 64-bit epoch ms (ms since Unix epoch).
;   Reading byte 8 latches the full 64-bit value.
;   Uses ONLY scratch registers: R0 (byte), R1 (accum), R9 (shift), R11 (addr).
w_epoch_fetch:
    ldi64 r11, 0xFFFF_FF00_0000_0B08   ; RTC EPOCH (+8)
    ld.b r1, r11                        ; byte 0 → R1 (triggers latch)
    addi r11, 1
    ld.b r0, r11                        ; byte 1
    lsli r0, 8
    or r1, r0
    addi r11, 1
    ld.b r0, r11                        ; byte 2
    lsli r0, 8
    lsli r0, 8
    or r1, r0
    addi r11, 1
    ld.b r0, r11                        ; byte 3
    ldi r9, 24
    shl r0, r9
    or r1, r0
    addi r11, 1
    ld.b r0, r11                        ; byte 4
    ldi64 r9, 32
    shl r0, r9
    or r1, r0
    addi r11, 1
    ld.b r0, r11                        ; byte 5
    ldi64 r9, 40
    shl r0, r9
    or r1, r0
    addi r11, 1
    ld.b r0, r11                        ; byte 6
    ldi64 r9, 48
    shl r0, r9
    or r1, r0
    addi r11, 1
    ld.b r0, r11                        ; byte 7
    ldi64 r9, 56
    shl r0, r9
    or r1, r0
    ; Push result
    subi r14, 8
    str r14, r1
    ret.l

; EPOCH! ( epoch-ms -- )
;   Set the wall clock (ms since the Unix epoch).  The RTC stages EPOCH
;   bytes 0-6; the byte-7 write commits all eight at once and marks the
;   wall clock valid, so a concurrent EPOCH@ never sees a torn value.
;   One setter at a time: two cores storing at once would mix staged bytes.
;   Intervals belong on MS@, which setting the wall clock never moves.
;   Uses ONLY scratch registers: R1 (value), R11 (addr).
w_epoch_store:
    ldn r1, r14
    addi r14, 8
    ldi64 r11, 0xFFFF_FF00_0000_0B08   ; RTC EPOCH (+8)
    st.b r11, r1                        ; byte 0 (staged)
    addi r11, 1
    lsri r1, 8
    st.b r11, r1                        ; byte 1 (staged)
    addi r11, 1
    lsri r1, 8
    st.b r11, r1                        ; byte 2 (staged)
    addi r11, 1
    lsri r1, 8
    st.b r11, r1                        ; byte 3 (staged)
    addi r11, 1
    lsri r1, 8
    st.b r11, r1                        ; byte 4 (staged)
    addi r11, 1
    lsri r1, 8
    st.b r11, r1                        ; byte 5 (staged)
    addi r11, 1
    lsri r1, 8
    st.b r11, r1                        ; byte 6 (staged)
    addi r11, 1
    lsri r1, 8
    st.b r11, r1                        ; byte 7 commits all eight
    ret.l

; EPOCH-VALID? ( -- flag )
;   True once the wall clock has been set since reset: by EPOCH!, by any
;   commit of EPOCH byte 7, or by the host seeding the clock.  Until then
;   EPOCH@ counts from zero and names no calendar instant.
;   Uses ONLY scratch registers: R0 (flag), R1 (status), R11 (addr).
w_epoch_valid:
    ldi64 r11, 0xFFFF_FF00_0000_0B1D   ; RTC EPOCH_STAT (+1D)
    ld.b r1, r11
    andi r1, 1                          ; bit 0 = VALID
    ldi r0, 0
    cmpi r1, 1
    brne .epoch_valid_return
    ldi64 r0, 0xFFFFFFFFFFFFFFFF
.epoch_valid_return:
    subi r14, 8
    str r14, r0
    ret.l

; RTC@ ( -- sec min hour day mon year dow )
;   Read all seven RTC calendar fields onto the data stack.
;   Uses ONLY scratch registers: R0, R1, R11 (addr).
;   Reads each field and pushes it immediately.
w_rtc_fetch:
    ldi64 r11, 0xFFFF_FF00_0000_0B10   ; RTC calendar base (+0x10)
    ld.b r1, r11                        ; SEC (+10)
    subi r14, 8
    str r14, r1
    addi r11, 1
    ld.b r1, r11                        ; MIN (+11)
    subi r14, 8
    str r14, r1
    addi r11, 1
    ld.b r1, r11                        ; HOUR (+12)
    subi r14, 8
    str r14, r1
    addi r11, 1
    ld.b r1, r11                        ; DAY (+13)
    subi r14, 8
    str r14, r1
    addi r11, 1
    ld.b r1, r11                        ; MON (+14)
    subi r14, 8
    str r14, r1
    addi r11, 1
    ld.b r1, r11                        ; YEAR_LO (+15)
    addi r11, 1
    ld.b r0, r11                        ; YEAR_HI (+16)
    lsli r0, 8
    or r1, r0                           ; year = (hi<<8)|lo
    subi r14, 8
    str r14, r1
    addi r11, 1
    ld.b r1, r11                        ; DOW (+17)
    subi r14, 8
    str r14, r1
    ret.l

; RTC! ( sec min hour day mon year -- )
;   Set the RTC calendar fields from the stack.
;   Uses ONLY scratch registers: R0, R1, R7, R9, R12, R13, R11 (addr).
w_rtc_store:
    ldi64 r11, 0xFFFF_FF00_0000_0B10   ; RTC calendar base (+0x10)
    ; Pop all 6 values into scratch registers (TOS=year, deepest=sec)
    ldn r7, r14                         ; year
    addi r14, 8
    ldn r13, r14                        ; mon
    addi r14, 8
    ldn r12, r14                        ; day
    addi r14, 8
    ldn r9, r14                         ; hour
    addi r14, 8
    ldn r0, r14                         ; min
    addi r14, 8
    ldn r1, r14                         ; sec
    addi r14, 8
    ; Write in register order to MMIO
    st.b r11, r1                        ; SEC (+10)
    addi r11, 1
    st.b r11, r0                        ; MIN (+11)
    addi r11, 1
    st.b r11, r9                        ; HOUR (+12)
    addi r11, 1
    st.b r11, r12                       ; DAY (+13)
    addi r11, 1
    st.b r11, r13                       ; MON (+14)
    addi r11, 1
    ; Write year as two bytes
    mov r0, r7
    st.b r11, r0                        ; YEAR_LO (+15)
    addi r11, 1
    lsri r0, 8
    st.b r11, r0                        ; YEAR_HI (+16)
    ret.l

; RTC-CTRL! ( ctrl -- )  write RTC CTRL register
;   bit 0: run, bit 1: alarm IRQ enable
w_rtc_ctrl_store:
    ldn r1, r14
    addi r14, 8
    ldi64 r11, 0xFFFF_FF00_0000_0B18   ; RTC CTRL (+18)
    st.b r11, r1
    ret.l

; RTC-ALARM! ( sec min hour -- )  set alarm time
w_rtc_alarm_store:
    ldi64 r11, 0xFFFF_FF00_0000_0B1A   ; RTC ALARM_SEC (+1A)
    ldn r3, r14                         ; hour
    addi r14, 8
    ldn r2, r14                         ; min
    addi r14, 8
    ldn r1, r14                         ; sec
    addi r14, 8
    st.b r11, r1                        ; ALARM_SEC (+1A)
    addi r11, 1
    st.b r11, r2                        ; ALARM_MIN (+1B)
    addi r11, 1
    st.b r11, r3                        ; ALARM_HOR (+1C)
    ret.l

; RTC-ACK ( -- )  clear RTC alarm flag (write-1-to-clear STATUS bit 0)
w_rtc_ack:
    ldi64 r11, 0xFFFF_FF00_0000_0B19   ; RTC STATUS (+19)
    ldi r1, 0x01
    st.b r11, r1
    ret.l

; EI! ( -- )  enable interrupts globally
w_ei:
    ei
    ret.l

; DI! ( -- )  disable interrupts globally
w_di:
    di
    ret.l

; ISR! ( xt slot -- )  install execution token at IVT slot
;   Writes xt to ivt_table + slot*8
w_isr_store:
    ldn r1, r14                         ; slot
    addi r14, 8
    ldn r2, r14                         ; xt
    addi r14, 8
    ldi r3, 3
    shl r1, r3                          ; slot * 8
    ldi64 r11, ivt_table
    add r11, r1
    str r11, r2                         ; write xt to IVT entry
    ret.l

; =====================================================================
;  BIOS v1.0 — New Word Implementations
; =====================================================================

; 2OVER ( a b c d -- a b c d a b )
w_2over:
    mov r11, r14
    addi r11, 24              ; point to a (4th item)
    ldn r0, r11               ; a
    mov r11, r14
    addi r11, 16              ; point to b (3rd item)
    ldn r7, r11               ; b
    subi r14, 8
    str r14, r0               ; push a
    subi r14, 8
    str r14, r7               ; push b
    ret.l

; 2SWAP ( a b c d -- c d a b )
w_2swap:
    ldn r1, r14               ; d (TOS)
    mov r11, r14
    addi r11, 8
    ldn r7, r11               ; c
    mov r9, r14
    addi r9, 16
    ldn r0, r9                ; b
    mov r13, r14
    addi r13, 24
    ldn r12, r13              ; a
    str r14, r0               ; TOS = b
    str r11, r12              ; NOS = a
    str r9, r1                ; 3OS = d
    str r13, r7               ; 4OS = c
    ret.l

; 2ROT ( a b c d e f -- c d e f a b )
w_2rot:
    ; Stack layout: r14->f, +8->e, +16->d, +24->c, +32->b, +40->a
    ldn r1, r14               ; f
    mov r11, r14
    addi r11, 8
    ldn r7, r11               ; e
    mov r11, r14
    addi r11, 16
    ldn r0, r11               ; d
    mov r11, r14
    addi r11, 24
    ldn r9, r11               ; c
    mov r11, r14
    addi r11, 32
    ldn r12, r11              ; b
    mov r11, r14
    addi r11, 40
    ldn r13, r11              ; a
    ; Write back: TOS=b, +8=a, +16=f, +24=e, +32=d, +40=c
    str r14, r12              ; TOS = b
    mov r11, r14
    addi r11, 8
    str r11, r13              ; NOS = a
    mov r11, r14
    addi r11, 16
    str r11, r1               ; 3OS = f
    mov r11, r14
    addi r11, 24
    str r11, r7               ; 4OS = e
    mov r11, r14
    addi r11, 32
    str r11, r0               ; 5OS = d
    mov r11, r14
    addi r11, 40
    str r11, r9               ; 6OS = c
    ret.l

; >= ( a b -- flag ) signed greater-or-equal
w_gte:
    ldn r1, r14               ; b
    addi r14, 8
    ldn r0, r14               ; a
    cmp r0, r1
    ; signed >=: true iff NOT(N xor V), i.e., N==V
    ldi r0, 0
    csrr r0, 0x00             ; FLAGS
    mov r7, r0
    lsri r7, 2
    andi r7, 0x01             ; N flag (bit 2)
    mov r11, r0
    lsri r11, 3
    andi r11, 0x01            ; V flag (bit 3)
    xor r7, r11               ; N^V: 1 = a < b, 0 = a >= b
    ldi r0, 0
    cmpi r7, 0
    brne w_gte_done            ; N^V=1 -> a < b -> false (r0=0)
    ldi64 r0, 0xFFFFFFFFFFFFFFFF
w_gte_done:
    str r14, r0
    ret.l

; <= ( a b -- flag ) signed less-or-equal
w_lte:
    ldn r1, r14               ; b
    addi r14, 8
    ldn r0, r14               ; a
    cmp r0, r1
    ; signed <=: true iff Z=1 OR (N xor V = 1)
    ldi r0, 0
    csrr r0, 0x00             ; FLAGS
    mov r7, r0
    andi r7, 0x01             ; Z flag (bit 0)
    cmpi r7, 0
    brne w_lte_true            ; Z=1 -> equal -> true
    mov r7, r0
    lsri r7, 2
    andi r7, 0x01             ; N flag
    mov r11, r0
    lsri r11, 3
    andi r11, 0x01            ; V flag
    xor r7, r11               ; N^V: 1 = a < b
    cmpi r7, 0
    brne w_lte_true            ; a < b -> true
    ldi r0, 0
    str r14, r0
    ret.l
w_lte_true:
    ldi64 r0, 0xFFFFFFFFFFFFFFFF
    str r14, r0
    ret.l

; U< ( a b -- flag ) unsigned less-than
w_u_lt:
    ldn r1, r14               ; b
    addi r14, 8
    ldn r0, r14               ; a
    cmp r0, r1
    ; After CMP a, b: C=1 iff u64(a) >= u64(b). C=0 iff a < b (unsigned)
    ldi r0, 0
    brcs w_u_lt_done           ; C=1 -> a >= b -> false
    ldi64 r0, 0xFFFFFFFFFFFFFFFF
w_u_lt_done:
    str r14, r0
    ret.l

; U> ( a b -- flag ) unsigned greater-than
w_u_gt:
    ldn r1, r14               ; b
    addi r14, 8
    ldn r0, r14               ; a
    cmp r0, r1
    ; After CMP a, b: G=1 iff u64(a) > u64(b)
    ldi r0, 0
    brle w_u_gt_done           ; G=0 -> a <= b -> false
    ldi64 r0, 0xFFFFFFFFFFFFFFFF
w_u_gt_done:
    str r14, r0
    ret.l

; OFF ( addr -- ) store 0 at addr
w_off:
    ldn r1, r14
    addi r14, 8
    ldi r7, 0
    str r1, r7
    ret.l

; W@ ( addr -- u16 ) fetch 16-bit LE value
w_wfetch:
    ldn r1, r14               ; addr
    ld.b r7, r1               ; low byte
    inc r1
    ld.b r0, r1               ; high byte
    lsli r0, 8
    or r7, r0
    str r14, r7
    ret.l

; W! ( u16 addr -- ) store 16-bit LE value
w_wstore:
    ldn r1, r14               ; addr
    addi r14, 8
    ldn r7, r14               ; value
    addi r14, 8
    st.b r1, r7               ; low byte
    mov r0, r7
    lsri r0, 8
    inc r1
    st.b r1, r0               ; high byte
    ret.l

; L@ ( addr -- u32 ) fetch 32-bit LE value
w_lfetch:
    ldn r1, r14               ; addr
    ldi r7, 0
    ld.b r0, r1
    or r7, r0                 ; byte 0
    inc r1
    ld.b r0, r1
    lsli r0, 8
    or r7, r0                 ; byte 1
    inc r1
    ld.b r0, r1
    lsli r0, 8
    lsli r0, 8
    or r7, r0                 ; byte 2
    inc r1
    ld.b r0, r1
    lsli r0, 8
    lsli r0, 8
    lsli r0, 8
    or r7, r0                 ; byte 3
    str r14, r7
    ret.l

; L! ( u32 addr -- ) store 32-bit LE value
w_lstore:
    ldn r1, r14               ; addr
    addi r14, 8
    ldn r7, r14               ; value
    addi r14, 8
    sex  r1                   ; R(X) = addr for STXI chain
    glo  r7                   ; D ← R7[7:0]
    stxi                      ; byte 0
    ghi  r7                   ; D ← R7[15:8]
    stxi                      ; byte 1
    mov  r0, r7
    lsri r0, 8
    lsri r0, 8
    glo  r0                   ; D ← R7[23:16]
    stxi                      ; byte 2
    ghi  r0                   ; D ← R7[31:24]
    stxi                      ; byte 3
    sex  r2                   ; restore XSEL
    ret.l

; .ZSTR ( addr -- ) print null-terminated string
w_zstr:
    ldn r9, r14
    addi r14, 8
w_zstr_loop:
    ld.b r1, r9
    cmpi r1, 0
    breq w_zstr_done
    sep  r4                 ; emit char (R4 = emit_char)
    inc r9
    br w_zstr_loop
w_zstr_done:
    ret.l

; UCHAR ( c -- C ) convert lowercase to uppercase
w_uchar:
    ldn r1, r14
    cmpi r1, 0x61             ; 'a'
    brcc w_uchar_done          ; C=0 -> r1 < 'a' -> not lowercase
    cmpi r1, 0x7B             ; 'z'+1
    brcs w_uchar_done          ; C=1 -> r1 >= 'z'+1 -> not lowercase
    subi r1, 0x20
    str r14, r1
w_uchar_done:
    ret.l

; TALIGN ( -- ) align HERE to next 64-byte boundary
w_talign:
    ldi64 r11, var_here
    ldn r0, r11               ; HERE
    mov r1, r0
    andi r1, 63               ; HERE mod 64
    cmpi r1, 0
    breq w_talign_done         ; already aligned
    ldi r7, 64
    sub r7, r1                ; bytes needed
    ldi64 r11, dict_preflight
    call.l r11
    add r0, r7                ; advance HERE
    ldi64 r11, var_here
    str r11, r0
w_talign_done:
    ret.l

; ABORT ( -- ) clear stacks, return to REPL.  On a worker it ends the job
; instead (worker_quit): the REPL and the EVALUATE depth are core 0's.
w_abort:
    csrr r0, 0x20
    cmpi r0, 0
    breq .w_abort_core0
    ldi64 r11, worker_quit
    call.l r11                ; never returns
.w_abort_core0:
    ; Reset foreground RS_FLOOR to layout base and install foreground bounds
    ; before moving R14 and R15.
    ldi64 r11, var_fg_rs_floor_base
    ldn r0, r11
    ldi64 r11, var_fg_rs_floor
    str r11, r0
    csrw 0x29, r0
    ldi64 r11, var_fg_ds_floor
    ldn r0, r11
    csrw 0x27, r0
    ldi64 r11, var_fg_ds_top
    ldn r0, r11
    csrw 0x28, r0
    ldi64 r11, var_fg_rs_top
    ldn r0, r11
    csrw 0x2A, r0
    mov r11, r2               ; compute DSP in scratch so R14 moves in bounds
    lsri r11, 1               ; DSP = ram_size / 2
    mov r14, r11
    mov r15, r2               ; reset RSP to ram_size
    ldi64 r11, forth_quit     ; QUIT resets the EVALUATE depth
    call.l r11                ; jump to QUIT (never returns)
    halt

; ABORT" (IMMEDIATE) -- state-smart conditional diagnostic and abort
;   In interpret state, parse the message and consume flag immediately.  A
;   true flag prints the counted TIB payload and enters ABORT; false continues
;   with the remainder of the input line without changing HERE.
;   At compile time, parses up to closing '"' and compiles:
;     [ pop flag, test, branch-if-zero past message+abort ]
;     [ inline string data ]
;     [ load string addr -> R10, call print_str, call w_abort ]
w_abort_quote:
    ; Check STATE before emitting anything into the dictionary.  Akashic uses
    ; top-level ABORT" for load-time ABI and constructor assertions.
    ldi64 r11, var_state
    ldn r11, r11
    cmpi r11, 0
    lbrne w_abq_compile

    ; ---- Interpret mode: parse a counted TIB payload, then test flag ----
    ldi64 r11, var_to_in
    ldn r13, r11              ; R13 = >IN
    ldi64 r9, tib_buffer
    ldi64 r11, var_tib_len
    ldn r7, r11               ; R7 = TIB length
    mov r12, r13              ; empty payload starts at EOL
    cmp r13, r7
    breq w_abq_interp_eol
    mov r11, r9
    add r11, r13
    ld.b r1, r11
    cmpi r1, 0x20
    brne w_abq_interp_start
    inc r13                   ; skip one delimiter space when present
w_abq_interp_start:
    mov r12, r13              ; R12 = payload start offset
w_abq_interp_scan:
    cmp r13, r7
    breq w_abq_interp_eol
    mov r11, r9
    add r11, r13
    ld.b r1, r11
    cmpi r1, 0x22             ; closing '"'
    breq w_abq_interp_close
    inc r13
    br w_abq_interp_scan
w_abq_interp_close:
    mov r7, r13               ; R7 = exclusive payload end
    inc r13                   ; consume closing quote
    br w_abq_interp_parsed
w_abq_interp_eol:
    mov r7, r13               ; unterminated payload extends through EOL
w_abq_interp_parsed:
    ldi64 r11, var_to_in
    str r11, r13
    ldn r0, r14               ; consume flag in both branches
    addi r14, 8
    cmpi r0, 0
    breq w_abq_interp_done
    add r9, r12               ; counted payload address
    mov r13, r7
    sub r13, r12
    mov r12, r13              ; print_counted takes R9/R12
    ldi64 r11, print_counted
    call.l r11
    ldi64 r11, w_abort
    call.l r11                ; never returns
    halt
w_abq_interp_done:
    ret.l

w_abq_compile:
    ; Compile: ldn r1, r14  (pop flag to r1)
    ; ldn rD, rE -> 0x50 0xDE  -> 0x50 0x1E
    ldi r1, 0x50
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x1E
    ldi64 r11, compile_byte
    call.l r11
    ; Compile: addi r14, 8  (drop from stack)
    ; addi rD, imm8 -> 0x62 0xDE 0xII -> 0x62 0xE0 0x08
    ldi r1, 0x62
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0xE0
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x08
    ldi64 r11, compile_byte
    call.l r11
    ; Compile: cmpi r1, 0 -> 0x66 0x10 0x00
    ldi r1, 0x66
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x10
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x00
    ldi64 r11, compile_byte
    call.l r11
    ; Compile: lbreq <skip> -> 0x41 XX XX (branch if flag was 0 = false)
    ldi r1, 0x41              ; LBREQ
    ldi64 r11, compile_byte
    call.l r11
    ; Save fixup address (points to offset bytes)
    ldi64 r11, var_here
    ldn r0, r11
    subi r14, 8
    str r14, r0               ; push fixup addr on data stack
    ; Placeholder offset (2 bytes)
    ldi r1, 0x00
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x00
    ldi64 r11, compile_byte
    call.l r11
    ; Compile LBR <over_string> to jump over inline string data
    ldi r1, 0x40              ; LBR opcode
    ldi64 r11, compile_byte
    call.l r11
    ; Save LBR fixup address on data stack
    ldi64 r11, var_here
    ldn r0, r11
    subi r14, 8
    str r14, r0               ; push LBR fixup addr
    ; Placeholder offset bytes
    ldi r1, 0x00
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x00
    ldi64 r11, compile_byte
    call.l r11
    ; Parse the string from input (up to closing '"')
    ldi64 r11, var_to_in
    ldn r0, r11               ; >IN
    ldi64 r9, tib_buffer
    ldi64 r11, var_tib_len
    ldn r7, r11               ; TIB length
    ; Skip leading space
    cmp r0, r7
    lbreq w_abq_empty
    mov r11, r9
    add r11, r0
    ld.b r1, r11
    cmpi r1, 0x20
    brne w_abq_nospc
    inc r0
w_abq_nospc:
    mov r12, r0               ; R12 = string start offset in TIB
w_abq_scan:
    cmp r0, r7
    breq w_abq_endstr
    mov r11, r9
    add r11, r0
    ld.b r1, r11
    cmpi r1, 0x22             ; '"'
    breq w_abq_endstr
    inc r0
    br w_abq_scan
w_abq_endstr:
    mov r13, r0
    sub r13, r12              ; R13 = string length
    ; Advance >IN past closing quote
    cmp r0, r7
    breq w_abq_no_advance
    inc r0
w_abq_no_advance:
    ldi64 r11, var_to_in
    str r11, r0
    ; Compile inline string bytes at HERE
    ldi64 r11, var_here
    ldn r0, r11               ; HERE = string start in code space
    mov r7, r13
    inc r7                    ; string bytes plus terminating NUL
    ldi64 r11, dict_preflight
    call.l r11
    ; Save string addr for later ldi64
    mov r7, r0                ; R7 = string address in code
    ldi r1, 0
w_abq_copy:
    cmp r1, r13
    breq w_abq_copy_done
    mov r11, r9               ; TIB base
    add r11, r12              ; + start offset
    add r11, r1               ; + index
    ld.b r11, r11             ; char from TIB
    mov r0, r7
    add r0, r1                ; code addr + index
    st.b r0, r11              ; write char
    inc r1
    br w_abq_copy
w_abq_copy_done:
    ; Null-terminate
    mov r0, r7
    add r0, r13
    ldi r11, 0
    st.b r0, r11
    ; Update HERE past string + null
    mov r0, r7
    add r0, r13
    inc r0
    ldi64 r11, var_here
    str r11, r0
    ; Resolve LBR <over_string> fixup
    ldn r9, r14               ; pop LBR fixup addr from data stack
    addi r14, 8
    ldi64 r11, var_here
    ldn r0, r11               ; current HERE (after string)
    mov r1, r0
    sub r1, r9
    subi r1, 2                ; offset = HERE - (fixup_addr + 2)
    mov r11, r1
    lsri r11, 8
    st.b r9, r11              ; high byte
    inc r9
    st.b r9, r1               ; low byte
    ; Now compile: ldi64 r10, <string_addr>; call print_str; call w_abort
    ; Use compile_byte for ldi64 r10 opcode bytes, then compile_call
    ; ldi64 r10: F0 60 A0 <8-byte LE addr>
    ldi r1, 0xF0
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x60
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0xA0              ; r10 nibble
    ldi64 r11, compile_byte
    call.l r11
    ; 8 bytes of string address (R7) in LE
    mov r1, r7
    andi r1, 0xFF
    ldi64 r11, compile_byte
    call.l r11
    mov r1, r7
    lsri r1, 8
    andi r1, 0xFF
    ldi64 r11, compile_byte
    call.l r11
    mov r1, r7
    lsri r1, 8
    lsri r1, 8
    andi r1, 0xFF
    ldi64 r11, compile_byte
    call.l r11
    mov r1, r7
    lsri r1, 8
    lsri r1, 8
    lsri r1, 8
    andi r1, 0xFF
    ldi64 r11, compile_byte
    call.l r11
    mov r1, r7
    lsri r1, 8
    lsri r1, 8
    lsri r1, 8
    lsri r1, 8
    andi r1, 0xFF
    ldi64 r11, compile_byte
    call.l r11
    mov r1, r7
    lsri r1, 8
    lsri r1, 8
    lsri r1, 8
    lsri r1, 8
    lsri r1, 8
    andi r1, 0xFF
    ldi64 r11, compile_byte
    call.l r11
    mov r1, r7
    lsri r1, 8
    lsri r1, 8
    lsri r1, 8
    lsri r1, 8
    lsri r1, 8
    lsri r1, 8
    andi r1, 0xFF
    ldi64 r11, compile_byte
    call.l r11
    mov r1, r7
    lsri r1, 8
    lsri r1, 8
    lsri r1, 8
    lsri r1, 8
    lsri r1, 8
    lsri r1, 8
    lsri r1, 8
    andi r1, 0xFF
    ldi64 r11, compile_byte
    call.l r11
    ; Compile: call.l print_str (13 bytes via compile_call)
    ldi64 r1, print_str
    ldi64 r11, compile_call
    call.l r11
    ; Compile: call.l w_abort (13 bytes via compile_call)
    ldi64 r1, w_abort
    ldi64 r11, compile_call
    call.l r11
    ; Normal path: LBR already resolved, skip to LBREQ resolution
    lbr w_abq_resolve_skip
w_abq_empty:
    ; Empty string case: resolve LBR <over_string> fixup first
    ldn r9, r14               ; pop LBR fixup addr
    addi r14, 8
    ldi64 r11, var_here
    ldn r0, r11               ; current HERE
    mov r1, r0
    sub r1, r9
    subi r1, 2
    mov r11, r1
    lsri r11, 8
    st.b r9, r11              ; high byte
    inc r9
    st.b r9, r1               ; low byte
w_abq_resolve_skip:
    ; Resolve the forward branch (LBREQ <skip>)
    ldn r9, r14               ; pop fixup addr
    addi r14, 8
    ldi64 r11, var_here
    ldn r0, r11               ; current HERE
    mov r1, r0
    sub r1, r9
    subi r1, 2                ; offset = HERE - (fixup_addr + 2)
    mov r7, r1
    lsri r7, 8
    st.b r9, r7               ; high byte
    inc r9
    st.b r9, r1               ; low byte
    ret.l

; LEAVE (IMMEDIATE) -- compile inline UNLOOP + forward branch
;   Stores fixup address in var_leave_fixups[leave_count].
;   LOOP/+LOOP resolves all fixups after their own code.
w_leave:
    ; Guard: compile-only
    ldi64 r11, var_state
    ldn r11, r11
    cmpi r11, 0
    brne w_leave_compile
    ldi64 r10, str_compile_only
    ldi64 r11, print_str
    call.l r11
    ldi64 r11, quit_keep_stack
    call.l r11                ; ends the line; never returns
w_leave_compile:
    ; Compile: addi r15, 16  -- unloop (drop limit+index from RSP)
    ; Encoding: 0x62 0xF0 0x10
    ldi r1, 0x62
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0xF0
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x10
    ldi64 r11, compile_byte
    call.l r11
    ; Compile: lbr <placeholder>  -- 0x40 XX XX
    ldi r1, 0x40              ; LBR unconditional
    ldi64 r11, compile_byte
    call.l r11
    ; Record fixup address (HERE points to first offset byte)
    ldi64 r11, var_here
    ldn r13, r11              ; R13 = fixup addr (preserved across compile_byte)
    ; Placeholder offset bytes
    ldi r1, 0x00
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x00
    ldi64 r11, compile_byte
    call.l r11
    ; Store fixup in var_leave_fixups[leave_count]
    ldi64 r11, var_leave_count
    ldn r1, r11               ; count
    ; Preserve the documented maximum of eight LEAVE-style fixups per loop,
    ; independent of any outer loop's entries in the shared stack.
    ldi64 r7, var_leave_base
    ldn r9, r7
    mov r0, r1
    sub r0, r9                 ; local count = top - current base
    cmpi r0, 8
    brcc w_leave_global_check  ; C=0 means local count < 8
    lbr w_leave_overflow
w_leave_global_check:
    ; The shared stack holds sixteen fully populated loop scopes.
    cmpi r1, 128
    brcc w_leave_ok            ; C=0 means global count < 128
w_leave_overflow:
    ldi64 r10, str_leave_overflow
    ldi64 r11, print_str
    call.l r11
    ldi64 r11, w_abort
    call.l r11
    ; unreachable
w_leave_ok:
    ; fixups[count] = fixup_addr (R13)
    mov r9, r1
    lsli r9, 3                ; count * 8
    ldi64 r7, var_leave_fixups
    add r7, r9
    str r7, r13               ; store fixup addr
    ; leave_count++
    inc r1
    str r11, r1               ; update var_leave_count
    ret.l

; 2/ ( n -- n/2 ) arithmetic shift right by 1
w_two_slash:
    ldn r1, r14
    asri r1, 1
    str r14, r1
    ret.l

; COUNT ( c-addr -- addr len ) convert counted string
w_count:
    ldn r1, r14               ; c-addr
    ld.b r7, r1               ; length byte
    inc r1                    ; addr past count byte
    str r14, r1               ; replace TOS with addr
    subi r14, 8
    str r14, r7               ; push len
    ret.l

; MOVE ( src dst u -- ) copy u bytes, handles overlap
w_move:
    ldn r12, r14              ; u
    addi r14, 8
    ldn r7, r14               ; dst → Rd
    addi r14, 8
    ldn r9, r14               ; src → Rs
    addi r14, 8
    cmpi r12, 0
    breq w_move_done
    ; Transfer length into R0 (implicit for CMOVE/CMOVE>)
    mov r0, r12
    ; If dst <= src: forward copy is safe
    cmp r7, r9
    breq w_move_done           ; same addresses, nothing to do
    brle w_move_fwd            ; G=0 after unsigned cmp -> dst <= src
    ; dst > src -- check for overlap
    mov r11, r9
    add r11, r12              ; src + u
    cmp r7, r11
    brcs w_move_fwd            ; C=1 -> dst >= src+u -> no overlap
    ; Backward copy (overlap: src < dst < src+u)
    cmove> r7, r9             ; EXT.STRING: backward block copy
    ret.l
w_move_fwd:
    cmove r7, r9              ; EXT.STRING: forward block copy
w_move_done:
    ret.l

; WITHIN ( n lo hi -- flag ) ANS: true if (n-lo) u< (hi-lo)
w_within:
    ldn r1, r14               ; hi
    addi r14, 8
    ldn r7, r14               ; lo
    addi r14, 8
    ldn r0, r14               ; n
    sub r0, r7                ; n - lo
    sub r1, r7                ; hi - lo
    ; unsigned compare: true if (n-lo) < (hi-lo)
    cmp r0, r1
    ; C=0 iff u64(n-lo) < u64(hi-lo)
    ldi r0, 0
    brcs w_within_done         ; C=1 -> (n-lo) >= (hi-lo) -> false
    ldi64 r0, 0xFFFFFFFFFFFFFFFF
w_within_done:
    str r14, r0
    ret.l

; FIND ( c-addr -- c-addr 0 | xt 1 | xt -1 )
w_find_forth:
    ldn r9, r14               ; c-addr (counted string)
    mov r13, r9               ; save original c-addr
    ld.b r12, r9              ; length
    inc r9                    ; name start
    ; Call find_word: R9=name, R12=len -> R9=entry or 0, R1=flags
    ldi64 r11, find_word
    call.l r11
    cmpi r9, 0
    breq w_find_miss
    ; Found -- get code field address
    mov r0, r1                ; save flags
    ldi64 r11, entry_to_code
    call.l r11
    ; R9 = xt (code field)
    str r14, r9               ; replace c-addr with xt
    ; Determine flag: IMMEDIATE -> 1, else -> -1
    mov r7, r0
    andi r7, 0x80
    subi r14, 8
    cmpi r7, 0
    brne w_find_imm
    ldi r1, 0
    dec r1                    ; -1
    str r14, r1
    ret.l
w_find_imm:
    ldi r1, 1
    str r14, r1
    ret.l
w_find_miss:
    str r14, r13              ; c-addr unchanged
    ldi r1, 0
    subi r14, 8
    str r14, r1
    ret.l

; SOURCE ( -- addr len ) return current input source
w_source:
    ldi64 r1, tib_buffer
    subi r14, 8
    str r14, r1
    ldi64 r11, var_tib_len
    ldn r1, r11
    subi r14, 8
    str r14, r1
    ret.l

; >IN ( -- addr ) push address of >IN variable
w_to_in:
    ldi64 r1, var_to_in
    subi r14, 8
    str r14, r1
    ret.l

; EVALUATE status codes shared by the checked evaluator surface:
;   0 = success
;   1 = undefined token
;   2 = input line exceeds the 255-byte TIB limit
;   3 = evaluator nesting depth exceeded
;   4 = unfinished compiler state (reported by EVALUATE-FINISH)
;   5 = source-level THROW caught by the KDOS checked wrapper
;
; Save one caller input frame.  var_eval_depth has already been incremented,
; so depth-1 is the frame index.  A nested EVALUATE reuses tib_buffer, so the
; caller's input is copied out here and back when the nested one ends.  The
; copy is the caller's live input: its active bytes and the one after them,
; eight at a time.  Every reader of tib_buffer stops at var_tib_len, so the
; bytes past the active length carry nothing a caller can come back to.
eval_input_save:
    subi r15, 8
    str r15, r9               ; preserve source address
    subi r15, 8
    str r15, r12              ; preserve source length

    ldi64 r11, var_eval_depth
    ldn r1, r11
    dec r1                    ; zero-based frame index
    mov r0, r1
    lsli r0, 3                ; metadata byte offset

    ldi64 r11, var_to_in
    ldn r12, r11
    ldi64 r11, eval_saved_to_in
    add r11, r0
    str r11, r12

    ldi64 r11, var_tib_len
    ldn r12, r11
    ldi64 r11, eval_saved_tib_len
    add r11, r0
    str r11, r12

    mov r13, r1
    lsli r13, 8               ; frame index * 256
    ldi64 r7, eval_saved_tib
    add r7, r13               ; destination frame
    ldi64 r9, tib_buffer      ; current caller TIB
    ; R12 holds the caller's active length, at most 255.  (len + 8) / 8
    ; cells cover its bytes and the one after them and end inside the
    ; 256-byte buffer and frame.
    addi r12, 8
    lsri r12, 3
eval_input_save_loop:
    cmpi r12, 0
    breq eval_input_save_done
    ldn r0, r9
    str r7, r0
    addi r9, 8
    addi r7, 8
    dec r12
    br eval_input_save_loop
eval_input_save_done:
    ldn r12, r15
    addi r15, 8
    ldn r9, r15
    addi r15, 8
    ret.l

; Restore and remove the innermost active input frame.  This is shared by the
; normal EVALUATE return path and EVALUATOR-UNWIND after KDOS catches a THROW.
eval_input_restore_one:
    ldi64 r11, var_eval_depth
    ldn r1, r11
    cmpi r1, 0
    lbreq eval_input_restore_done
    dec r1                    ; zero-based frame index

    mov r13, r1
    lsli r13, 8
    ldi64 r9, eval_saved_tib
    add r9, r13               ; saved caller TIB
    ldi64 r7, tib_buffer      ; live TIB
    ; Copy back the cells eval_input_save took for this frame's length.
    mov r0, r1
    lsli r0, 3
    ldi64 r11, eval_saved_tib_len
    add r11, r0
    ldn r10, r11
    addi r10, 8
    lsri r10, 3
eval_input_restore_loop:
    cmpi r10, 0
    breq eval_input_restore_meta
    ldn r0, r9
    str r7, r0
    addi r9, 8
    addi r7, 8
    dec r10
    br eval_input_restore_loop

eval_input_restore_meta:
    ldi64 r11, var_eval_depth
    ldn r1, r11
    dec r1                    ; recover frame index
    mov r0, r1
    lsli r0, 3

    ldi64 r11, eval_saved_tib_len
    add r11, r0
    ldn r12, r11
    ldi64 r11, var_tib_len
    str r11, r12

    ldi64 r11, eval_saved_to_in
    add r11, r0
    ldn r12, r11
    ldi64 r11, var_to_in
    str r11, r12

    ldi64 r11, var_eval_depth
    str r11, r1               ; depth := depth - 1
eval_input_restore_done:
    ret.l
;
; EVALUATOR-UNWIND ( depth -- )
; Restore complete abandoned EVALUATE input frames down to a caller-owned
; checkpoint.  Negative checkpoints and values above active depth are ignored.
w_evaluator_unwind:
    ldn r12, r14
    addi r14, 8
    cmpi r12, 0
    lbrmi w_evaluator_unwind_done
    ldi64 r11, var_eval_depth
    ldn r1, r11
    cmp r12, r1
    lbrgt w_evaluator_unwind_done
    subi r15, 8
    str r15, r12              ; keep target below helper call frames
w_evaluator_unwind_loop:
    ldi64 r11, var_eval_depth
    ldn r1, r11
    ldn r12, r15
    cmp r1, r12
    breq w_evaluator_unwind_pop
    ldi64 r11, eval_input_restore_one
    call.l r11
    lbr w_evaluator_unwind_loop
w_evaluator_unwind_pop:
    addi r15, 8
w_evaluator_unwind_done:
    ret.l
;
; EVALUATE ( addr len -- ) interpret a string as Forth source.
; The legacy stack contract is retained.  Errors are also recorded in
; EVAL-STATUS and the diagnostic fields, but no status cell is returned.
w_evaluate:
    ; A top-level call starts a fresh status.  Nested calls share the
    ; outer call's status so the first failure remains sticky.
    ldi64 r11, var_eval_depth
    ldn r1, r11
    cmpi r1, 0
    brne w_eval_status_ready
    ldi64 r11, eval_diag_clear
    call.l r11
w_eval_status_ready:
    ; Do not run another nested string after an earlier nested failure.
    ldi64 r11, var_eval_depth
    ldn r1, r11
    cmpi r1, 0
    breq w_eval_check_depth
    ldi64 r11, var_eval_status
    ldn r1, r11
    cmpi r1, 0
    breq w_eval_check_depth
    addi r14, 16              ; drop addr len, preserve first status
    ret.l
w_eval_check_depth:
    ; Check nesting depth limit (max 16)
    ldi64 r11, var_eval_depth
    ldn r1, r11
    cmpi r1, 15
    lbrgt w_eval_depth_err
    ; Increment depth
    inc r1
    str r11, r1
    ldn r12, r14              ; len
    addi r14, 8
    ldn r9, r14               ; addr
    addi r14, 8
    ; The TIB has room for at most 255 source bytes plus its terminator.
    ; Reject overlong input outright: truncating here can compile a valid
    ; prefix while silently discarding the rest of a definition.
    ldi r1, 255
    cmp r12, r1
    lbrgt w_eval_len_err
    ; A line with no token, or whose first token starts with a backslash,
    ; does nothing, and files are full of them.  It ends here: after every
    ; check above, so its statuses are the ones any line gets, and before
    ; the caller's input is saved and the line copied.  While a false [IF]
    ; is skipping, every line is scanned for the words that end the skip,
    ; so such a line then takes the ordinary way.
    ldi64 r11, var_cond_skip_type
    ldn r1, r11
    cmpi r1, 0
    brne w_eval_enter
    mov r11, r9               ; scan pointer
    mov r1, r12               ; bytes left
w_eval_blank_scan:
    cmpi r1, 0
    breq w_eval_blank         ; spaces only, or nothing at all
    ld.b r0, r11
    cmpi r0, 0x20
    brne w_eval_blank_token
    inc r11
    dec r1
    br w_eval_blank_scan
w_eval_blank_token:
    cmpi r0, 0x5C             ; '\'
    brne w_eval_enter
w_eval_blank:
    ; Give back the depth taken above; nothing else was touched.
    ldi64 r11, var_eval_depth
    ldn r1, r11
    dec r1
    str r11, r1
    ret.l
w_eval_enter:
    ; Preserve the caller's input context outside RSP.  A later
    ; source-level THROW may unwind the CPU stacks before w_eval_done runs.
    ldi64 r11, eval_input_save
    call.l r11
    ; Copy source string into TIB (length was checked above): whole cells
    ; while eight bytes or more remain, then the rest a byte at a time, so
    ; that nothing past the string is read and nothing past its length
    ; written.
    ldi64 r7, tib_buffer
    mov r13, r9               ; source cursor
    mov r1, r12               ; bytes left
w_eval_copy:
    cmpi r1, 8
    brcc w_eval_copy_tail     ; fewer than eight left
    ldn r0, r13
    str r7, r0
    addi r13, 8
    addi r7, 8
    subi r1, 8
    br w_eval_copy
w_eval_copy_tail:
    cmpi r1, 0
    breq w_eval_copy_done
    ld.b r0, r13
    st.b r7, r0
    inc r13
    inc r7
    dec r1
    br w_eval_copy_tail
w_eval_copy_done:
    ; Set up new input
    ldi64 r11, var_tib_len
    str r11, r12
    ldi r1, 0
    ldi64 r11, var_to_in
    str r11, r1
    ; Run the interpreter loop
w_eval_loop:
    ; --- [IF]/[ELSE] skip-mode resume across EVALUATE boundaries ---
    ; If a previous EVALUATE hit EOL while skipping, var_cond_skip_type
    ; is still > 0.  Continue the skip scan on this new line.
    ldi64 r11, var_cond_skip_type
    ldn r1, r11
    cmpi r1, 0
    lbrne w_eval_cond_resume
w_eval_loop_normal:
    ldi64 r11, parse_word
    call.l r11
    cmpi r12, 0
    lbreq w_eval_done
    ; Any token starting with '\' is a line comment (\foo, \\, \n etc.)
    ld.b r0, r9
    cmpi r0, 0x5C             ; '\'
    lbreq w_eval_done
    ; Look up word
    ldi64 r11, find_word
    call.l r11
    cmpi r9, 0
    lbreq w_eval_try_num
    ; Save entry address for on-machine token recording while active.
    ldi64 r11, var_tokrec_active
    ldn r0, r11
    cmpi r0, 0
    breq w_eval_fw_call
    ldi64 r11, var_tokrec_cand
    str r11, r9
w_eval_fw_call:
    ldi64 r11, interp_found_word
    call.l r11
    cmpi r0, 0
    brne w_eval_fw_run
    ; Compiled: nothing ran. Record if active.
    ldi64 r11, var_tokrec_active
    ldn r0, r11
    cmpi r0, 0
    lbreq w_eval_loop
    ldi64 r11, tokrec_emit_word_compiled
    call.l r11
    lbr w_eval_loop
w_eval_fw_run:
    ldi64 r11, var_tokrec_active
    ldn r0, r11
    cmpi r0, 0
    breq w_eval_fw_do_run
    ldi64 r11, tokrec_before_run
    call.l r11
w_eval_fw_do_run:
    call.l r9
    ; A word may invoke EVALUATE recursively.  Stop this source line as
    ; soon as that nested evaluation records an error.
    ldi64 r11, var_eval_status
    ldn r1, r11
    cmpi r1, 0
    lbrne w_eval_done
    ldi64 r11, var_tokrec_active
    ldn r0, r11
    cmpi r0, 0
    lbreq w_eval_loop
    ldi64 r11, tokrec_after_run
    call.l r11
    lbr w_eval_loop
w_eval_try_num:
    ldi64 r11, var_word_addr
    ldn r9, r11
    ldi64 r11, var_word_len
    ldn r12, r11
    ldi64 r11, parse_number
    call.l r11
    cmpi r0, 0
    lbreq w_eval_undef
    ldi64 r11, var_tokrec_active
    ldn r0, r11
    cmpi r0, 0
    breq w_eval_num_call
    ldi64 r11, var_tokrec_num
    str r11, r1
w_eval_num_call:
    ldi64 r11, interp_found_number
    call.l r11
    ldi64 r11, var_tokrec_active
    ldn r0, r11
    cmpi r0, 0
    lbreq w_eval_loop
    ldi64 r11, tokrec_emit_number
    call.l r11
    lbr w_eval_loop
w_eval_undef:
    ; Record a stable token copy and its zero-based TIB column before
    ; printing.  The caller may safely inspect it after TIB restoration.
    ldi r1, 1
    ldi64 r11, var_eval_status
    str r11, r1
    ldi64 r11, eval_diag_capture_token
    call.l r11
    ; Check if inside FSLOAD (var_fsload_line > 0)
    ldi64 r11, var_fsload_line
    ldn r11, r11
    cmpi r11, 0
    breq w_eval_undef_no_ctx
    ; Print "  line "
    subi r15, 8
    str r15, r11              ; save line number
    ldi64 r10, str_line_prefix
    ldi64 r11, print_str
    call.l r11
    ; Print line number
    ldn r1, r15
    addi r15, 8
    ldi64 r11, print_number
    call.l r11
    ; Print ": "
    ldi64 r10, str_colon_space
    ldi64 r11, print_str
    call.l r11
w_eval_undef_no_ctx:
    ldi64 r11, var_word_addr
    ldn r9, r11
    ldi64 r11, var_word_len
    ldn r12, r11
    ldi64 r11, print_counted
    call.l r11
    ldi64 r10, str_undefined
    ldi64 r11, print_str
    call.l r11
    lbr w_eval_done

; --- [IF]/[ELSE] skip-mode resume across EVALUATE boundaries -----------
; Called when var_cond_skip_type > 0 at the start of w_eval_loop.
; Scans tokens for [IF]/[ELSE]/[THEN] keywords, adjusting var_cond_depth.
; On EOL, falls through to w_eval_done to return to the FSLOAD driver
; which feeds the next line via EVALUATE.
w_eval_cond_resume:
    ldi64 r11, parse_word
    call.l r11
    ; R9=word addr, R12=length  (0 = end of line)
    cmpi r12, 0
    lbreq w_eval_done          ; EOL → return for next EVALUATE call
    ; Check for [IF] (4 chars) — increment depth
    cmpi r12, 4
    brne w_eval_cr_not_if
    ldi64 r11, str_cond_if
    ldi64 r13, cond_str_cmp
    call.l r13
    cmpi r0, 1
    brne w_eval_cr_not_if
    ldi64 r11, var_cond_depth
    ldn r1, r11
    addi r1, 1
    str r11, r1
    lbr w_eval_cond_resume
w_eval_cr_not_if:
    ; Check for [ELSE] (6 chars) — stops only during IF-skip at depth 1
    cmpi r12, 6
    brne w_eval_cr_not_else
    ldi64 r11, str_cond_else
    ldi64 r13, cond_str_cmp
    call.l r13
    cmpi r0, 1
    brne w_eval_cr_not_else
    ; Only IF-skip (type 1) stops at [ELSE]; ELSE-skip ignores it
    ldi64 r11, var_cond_skip_type
    ldn r1, r11
    cmpi r1, 1
    brne w_eval_cond_resume    ; ELSE-skip → ignore [ELSE]
    ; IF-skip: check depth
    ldi64 r11, var_cond_depth
    ldn r1, r11
    cmpi r1, 1
    lbrne w_eval_cond_resume   ; nested → keep skipping
    ; depth==1, [ELSE] → stop skipping, execute ELSE branch
    ldi r1, 0
    str r11, r1               ; var_cond_depth = 0
    ldi64 r11, var_cond_skip_type
    str r11, r1               ; var_cond_skip_type = 0
    ldi64 r11, tokrec_emit_skipped
    call.l r11
    lbr w_eval_loop_normal     ; resume normal interpretation
w_eval_cr_not_else:
    ; Check for [THEN] (6 chars)
    cmpi r12, 6
    lbrne w_eval_cond_resume   ; not [THEN], keep skipping
    ldi64 r11, str_cond_then
    ldi64 r13, cond_str_cmp
    call.l r13
    cmpi r0, 1
    lbrne w_eval_cond_resume
    ; [THEN] — decrement depth
    ldi64 r11, var_cond_depth
    ldn r1, r11
    subi r1, 1
    str r11, r1
    cmpi r1, 0
    lbrne w_eval_cond_resume   ; still nested
    ; depth==0, done skipping
    ldi64 r11, var_cond_skip_type
    str r11, r1               ; var_cond_skip_type = 0 (r1 is 0)
    ldi64 r11, tokrec_emit_skipped
    call.l r11
    lbr w_eval_loop_normal     ; resume normal interpretation

w_eval_done:
    ; Restore caller TIB bytes, length, >IN, and evaluator depth together.
    ldi64 r11, eval_input_restore_one
    call.l r11
    ret.l

w_eval_len_err:
    ; Length failure occurs after depth increment but before input-state
    ; save, so only the evaluator depth needs unwinding here.
    ldi r1, 2
    ldi64 r11, var_eval_status
    str r11, r1
    ldi r1, 0
    ldi64 r11, var_eval_column
    str r11, r1
    ldi64 r11, var_eval_token_len
    str r11, r1
    ldi64 r11, var_eval_depth
    ldn r1, r11
    dec r1
    str r11, r1
    ldi64 r10, str_eval_length
    ldi64 r11, print_str
    call.l r11
    ret.l

w_eval_depth_err:
    ; Depth limit exceeded — drop args and print error
    addi r14, 16              ; drop addr len
    ldi r1, 3
    ldi64 r11, var_eval_status
    str r11, r1
    ldi r1, 0
    ldi64 r11, var_eval_column
    str r11, r1
    ldi64 r11, var_eval_token_len
    str r11, r1
    ldi64 r10, str_eval_depth
    ldi64 r11, print_str
    call.l r11
    ret.l

; Clear per-operation status and token/column/throw diagnostics.  The line field
; is caller-owned context: SOURCE-EVALUATE-CHECKED and FSLOAD set it before
; each line, and it intentionally survives until the next caller changes it.
eval_diag_clear:
    ldi r1, 0
    ldi64 r11, var_eval_status
    str r11, r1
    ldi64 r11, var_eval_column
    str r11, r1
    ldi64 r11, var_eval_token_len
    str r11, r1
    ldi64 r11, var_eval_throw
    str r11, r1
    ret.l

; Capture var_word_addr/var_word_len in the stable diagnostic buffer.
; Token lengths cannot exceed 255 because EVALUATE rejects longer lines.
eval_diag_capture_token:
    ldi64 r11, var_word_addr
    ldn r9, r11
    ldi64 r11, tib_buffer
    mov r1, r9
    sub r1, r11
    ldi64 r11, var_eval_column
    str r11, r1
    ldi64 r11, var_word_len
    ldn r12, r11
    ldi64 r11, var_eval_token_len
    str r11, r12
    ldi64 r7, eval_token_buffer
    ldi r1, 0
eval_diag_token_copy:
    cmp r1, r12
    breq eval_diag_token_done
    mov r11, r9
    add r11, r1
    ld.b r0, r11
    mov r11, r7
    add r11, r1
    st.b r11, r0
    inc r1
    br eval_diag_token_copy
eval_diag_token_done:
    ret.l

; =====================================================================
;  TOKEN-REPLAY — run a recorded token stream
; =====================================================================
; TOKEN-REPLAY ( rec-addr rec-len tab-addr tab-slots -- )
;
; A token stream is what the interpreter did with a source file, written
; down: which words it found, which numbers, and the text each parsing
; word took.  Replaying it does the same work without splitting text into
; tokens and with one dictionary search for each name instead of one for
; each use.  Every found word and number goes through interp_found_word and
; interp_found_number, as a token of a source line does, so the dictionary
; that results is the one the source would have built.
;
; The stream is a sequence of records.  A first byte below 0xF0 starts a
; two-byte slot number, high byte first: the word in that slot of the
; table.  Otherwise the first byte is one of
;
;   F0 n name   IMPORT   look NAME up now, put it in the next slot, and
;                        treat it as the word found
;   F1 b        NUM1     a number, one signed byte
;   F2 h        NUM2     two bytes, signed
;   F3 w        NUM4     four bytes, signed
;   F4 q        NUM8     eight bytes
;   F5 n text   TEXT     the input for the next word: what it parses
;   F6          LINE     the next source line begins
;   F7 h        LINES    H source lines on, two bytes
;   F8          SKIPPED  the skip a false [IF] or an [ELSE] began ends here
;   F9          DEFINED  the word whose definition the last record completed
;                        (LATEST) takes the next slot
;   FF          END
;
; The table is TAB-SLOTS cells at TAB-ADDR, filled by this word in the order
; of the IMPORT and DEFINED records.  No record reads or writes outside the stream or
; the table: a slot must have been filled, an IMPORT needs a free slot, and
; a record that would pass REC-LEN ends the replay.
;
; Statuses are EVALUATE's, with two more.  6: the stream is malformed.
; 7: the stream does not match this system: conditional compilation took
; another branch than it did when the stream was recorded, or a word the
; stream ran took entries out of the dictionary (LATEST!, DICT-ROLLBACK),
; after which the table's entries cannot be trusted.
; A name that IMPORT cannot find is status 1 with the name as the token.
; The input a caller was reading is saved and restored as EVALUATE's is.
w_token_replay:
    ; A top-level call starts a fresh status, as EVALUATE's does.
    ldi64 r11, var_eval_depth
    ldn r1, r11
    cmpi r1, 0
    brne w_tok_status_ready
    ldi64 r11, eval_diag_clear
    call.l r11
w_tok_status_ready:
    ; Run nothing after an earlier nested failure.
    ldi64 r11, var_eval_depth
    ldn r1, r11
    cmpi r1, 0
    breq w_tok_check_depth
    ldi64 r11, var_eval_status
    ldn r1, r11
    cmpi r1, 0
    breq w_tok_check_depth
    addi r14, 32              ; drop the arguments, keep the first status
    ret.l
w_tok_check_depth:
    ldi64 r11, var_eval_depth
    ldn r1, r11
    cmpi r1, 15
    lbrgt w_tok_depth_err
    inc r1
    str r11, r1
    ; Keep the caller's input; this replay's own starts empty.
    ldi64 r11, eval_input_save
    call.l r11
    ldi r1, 0
    ldi64 r11, var_tib_len
    str r11, r1
    ldi64 r11, var_to_in
    str r11, r1
    ; The replay's state lives on the return stack, below whatever the
    ; words it runs push there:
    ;   +0 cursor  +8 end  +16 table  +24 slots  +32 slots filled  +40 line
    ;   +48 the dictionary's unlink count when the replay began
    subi r15, 56
    mov r11, r14
    ldn r0, r11               ; tab-slots
    addi r11, 8
    ldn r7, r11               ; tab-addr
    addi r11, 8
    ldn r12, r11              ; rec-len
    addi r11, 8
    ldn r9, r11               ; rec-addr
    addi r14, 32
    add r12, r9               ; end
    str r15, r9
    mov r11, r15
    addi r11, 8
    str r11, r12
    addi r11, 8
    str r11, r7
    addi r11, 8
    str r11, r0
    addi r11, 8
    ldi r1, 0
    str r11, r1
    addi r11, 8
    str r11, r1
    addi r11, 8
    ldi64 r7, var_dict_unlinks
    ldn r7, r7
    str r11, r7
    cmp r12, r9
    lbrcc w_tok_bad           ; the stream wraps the address space

w_tok_loop:
    ldn r9, r15               ; cursor
    mov r11, r15
    addi r11, 8
    ldn r12, r11              ; end
    cmp r9, r12
    lbrcs w_tok_bad           ; the stream ended without END
    ld.b r0, r9
    ldi r7, 0xF0
    cmp r0, r7
    lbrcs w_tok_opcode
    ; ---- a word by its slot ----
    mov r11, r9
    addi r11, 2
    cmp r12, r11
    lbrcc w_tok_bad
    str r15, r11              ; cursor past the record
    inc r9
    ld.b r7, r9
    lsli r0, 8
    or r0, r7                 ; slot number
    mov r11, r15
    addi r11, 32
    ldn r7, r11               ; slots filled
    cmp r0, r7
    lbrcs w_tok_bad           ; a slot no IMPORT has filled
    lsli r0, 3
    mov r11, r15
    addi r11, 16
    ldn r9, r11               ; table
    add r9, r0
    ldn r9, r9                ; dictionary entry
w_tok_word:
    mov r11, r9
    addi r11, 8
    ld.b r1, r11              ; flags byte
    ldi64 r11, interp_found_word
    call.l r11
    cmpi r0, 0
    lbreq w_tok_loop          ; compiled: nothing ran
    call.l r9
    ; The word ran.  Whatever input it was given is spent.
    ldi64 r11, var_tib_len
    ldn r1, r11
    ldi64 r11, var_to_in
    str r11, r1
    ; Stop as soon as an evaluation nested in it records an error.
    ldi64 r11, var_eval_status
    ldn r1, r11
    cmpi r1, 0
    lbrne w_tok_done
    ; The table holds entry addresses.  They stand only while no entry
    ; has been taken out of the dictionary.
    ldi64 r11, var_dict_unlinks
    ldn r1, r11
    mov r11, r15
    addi r11, 48
    ldn r0, r11
    cmp r1, r0
    lbrne w_tok_mismatch
    ; A false [IF], or an [ELSE] after a true one, begins a skip.  The
    ; source text it would skip is not in the stream; the stream marks
    ; where the skip ended.
    ldi64 r11, var_cond_skip_type
    ldn r1, r11
    cmpi r1, 0
    lbreq w_tok_loop
    ldn r9, r15
    mov r11, r15
    addi r11, 8
    ldn r12, r11
    cmp r9, r12
    lbrcs w_tok_mismatch
    ld.b r0, r9
    ldi r7, 0xF8
    cmp r0, r7
    lbrne w_tok_mismatch      ; recorded with the other branch taken
    inc r9
    str r15, r9
    ldi r1, 0
    ldi64 r11, var_cond_skip_type
    str r11, r1
    ldi64 r11, var_cond_depth
    str r11, r1
    lbr w_tok_loop

w_tok_opcode:
    ; R0 = opcode, R9 = cursor, R12 = end
    ldi r7, 0xF1
    cmp r0, r7
    breq w_tok_num1
    ldi r7, 0xF6
    cmp r0, r7
    lbreq w_tok_line
    ldi r7, 0xF0
    cmp r0, r7
    lbreq w_tok_import
    ldi r7, 0xF5
    cmp r0, r7
    lbreq w_tok_text
    ldi r7, 0xF9
    cmp r0, r7
    lbreq w_tok_defined
    ldi r7, 0xF2
    cmp r0, r7
    breq w_tok_num2
    ldi r7, 0xF3
    cmp r0, r7
    breq w_tok_num4
    ldi r7, 0xF4
    cmp r0, r7
    breq w_tok_num8
    ldi r7, 0xF7
    cmp r0, r7
    lbreq w_tok_lines
    ldi r7, 0xFF
    cmp r0, r7
    lbreq w_tok_done
    ldi r7, 0xF8
    cmp r0, r7
    lbreq w_tok_mismatch      ; a skip ended here when it was recorded
    lbr w_tok_bad

w_tok_num1:
    mov r11, r9
    addi r11, 2
    cmp r12, r11
    lbrcc w_tok_bad
    str r15, r11
    inc r9
    ld.sb r1, r9
    br w_tok_number
w_tok_num2:
    mov r11, r9
    addi r11, 3
    cmp r12, r11
    lbrcc w_tok_bad
    str r15, r11
    inc r9
    ld.sh r1, r9
    br w_tok_number
w_tok_num4:
    mov r11, r9
    addi r11, 5
    cmp r12, r11
    lbrcc w_tok_bad
    str r15, r11
    inc r9
    ld.sw r1, r9
    br w_tok_number
w_tok_num8:
    mov r11, r9
    addi r11, 9
    cmp r12, r11
    lbrcc w_tok_bad
    str r15, r11
    inc r9
    ldn r1, r9
w_tok_number:
    ldi64 r11, interp_found_number
    call.l r11
    lbr w_tok_loop

w_tok_line:
    inc r9
    str r15, r9
    ldi r0, 1
w_tok_line_add:
    mov r11, r15
    addi r11, 40
    ldn r1, r11
    add r1, r0
    str r11, r1
    ldi64 r11, var_eval_line
    str r11, r1
    lbr w_tok_loop
w_tok_lines:
    mov r11, r9
    addi r11, 3
    cmp r12, r11
    lbrcc w_tok_bad
    str r15, r11
    inc r9
    ld.h r0, r9
    br w_tok_line_add

w_tok_text:
    ; F5 n text: the input of the next word
    mov r11, r9
    addi r11, 2
    cmp r12, r11
    lbrcc w_tok_bad
    inc r9
    ld.b r13, r9              ; length, at most 255
    inc r9                    ; the text
    mov r11, r9
    add r11, r13
    cmp r12, r11
    lbrcc w_tok_bad
    str r15, r11              ; cursor past the text
    ldi64 r7, tib_buffer
    mov r1, r13
w_tok_text_copy:
    cmpi r1, 0
    breq w_tok_text_set
    ld.b r0, r9
    st.b r7, r0
    inc r9
    inc r7
    dec r1
    br w_tok_text_copy
w_tok_text_set:
    ldi64 r11, var_tib_len
    str r11, r13
    ldi r1, 0
    ldi64 r11, var_to_in
    str r11, r1
    lbr w_tok_loop

w_tok_import:
    ; F0 n name: find NAME as a source line would at this point
    mov r11, r9
    addi r11, 2
    cmp r12, r11
    lbrcc w_tok_bad
    inc r9
    ld.b r13, r9              ; name length
    inc r9                    ; the name
    cmpi r13, 0
    lbreq w_tok_bad
    mov r11, r9
    add r11, r13
    cmp r12, r11
    lbrcc w_tok_bad
    str r15, r11              ; cursor past the name
    mov r11, r15
    addi r11, 32
    ldn r0, r11               ; slots filled
    mov r11, r15
    addi r11, 24
    ldn r7, r11               ; slots in the table
    cmp r0, r7
    lbrcs w_tok_bad           ; the table is full
    mov r12, r13
    ldi64 r11, var_word_addr
    str r11, r9
    ldi64 r11, var_word_len
    str r11, r12
    ldi64 r11, find_word
    call.l r11
    ; R9 = entry (0 = not found)
    cmpi r9, 0
    lbreq w_tok_undefined
    mov r11, r15
    addi r11, 32
    ldn r0, r11
    mov r7, r0
    inc r7
    str r11, r7               ; one more slot filled
    lsli r0, 3
    mov r11, r15
    addi r11, 16
    ldn r7, r11
    add r7, r0
    str r7, r9                ; this slot holds the entry
    lbr w_tok_word

w_tok_defined:
    ; F9: LATEST, the word just defined, takes the next slot
    inc r9
    str r15, r9
    mov r11, r15
    addi r11, 32
    ldn r0, r11               ; slots filled
    mov r11, r15
    addi r11, 24
    ldn r7, r11               ; slots in the table
    cmp r0, r7
    lbrcs w_tok_bad           ; the table is full
    ldi64 r11, var_latest
    ldn r9, r11
    cmpi r9, 0
    lbreq w_tok_bad           ; nothing is defined
    mov r11, r15
    addi r11, 32
    mov r7, r0
    inc r7
    str r11, r7               ; one more slot filled
    lsli r0, 3
    mov r11, r15
    addi r11, 16
    ldn r7, r11
    add r7, r0
    str r7, r9
    lbr w_tok_loop

w_tok_undefined:
    ; As for a source token that is neither a word nor a number.
    ldi r1, 1
    ldi64 r11, var_eval_status
    str r11, r1
    ldi64 r11, eval_diag_capture_token
    call.l r11
    ldi r1, 0
    ldi64 r11, var_eval_column
    str r11, r1
    ldi64 r11, var_word_addr
    ldn r9, r11
    ldi64 r11, var_word_len
    ldn r12, r11
    ldi64 r11, print_counted
    call.l r11
    ldi64 r10, str_undefined
    ldi64 r11, print_str
    call.l r11
    br w_tok_done

w_tok_bad:
    ldi r1, 6
    ldi64 r10, str_token_bad
    br w_tok_fail
w_tok_mismatch:
    ldi r1, 7
    ldi64 r10, str_token_mismatch
w_tok_fail:
    ldi64 r11, var_eval_status
    str r11, r1
    ldi r1, 0
    ldi64 r11, var_eval_column
    str r11, r1
    ldi64 r11, var_eval_token_len
    str r11, r1
    ldi64 r11, print_str
    call.l r11
w_tok_done:
    addi r15, 56
    ldi64 r11, eval_input_restore_one
    call.l r11
    ret.l

w_tok_depth_err:
    addi r14, 32              ; drop the arguments
    ldi r1, 3
    ldi64 r11, var_eval_status
    str r11, r1
    ldi r1, 0
    ldi64 r11, var_eval_column
    str r11, r1
    ldi64 r11, var_eval_token_len
    str r11, r1
    ldi64 r10, str_eval_depth
    ldi64 r11, print_str
    call.l r11
    ret.l

; EVALUATE-CHECKED ( addr len -- status )
; Checked wrapper around the legacy evaluator.  Source stack effects are
; preserved and the status cell is pushed after evaluation returns.
w_evaluate_checked:
    ldi64 r11, w_evaluate
    call.l r11
    ldi64 r11, var_eval_status
    ldn r1, r11
    subi r14, 8
    str r14, r1
    ret.l

; EVALUATE-FINISH ( -- status )
; Finalize a multi-line checked compilation.  STATE and the evaluator's
; cross-line control bookkeeping must all be idle at end-of-source.
w_evaluate_finish:
    ldi64 r11, eval_diag_clear
    call.l r11
    ldi64 r11, var_compile_active
    ldn r1, r11
    cmpi r1, 0
    brne w_eval_finish_unfinished
    ldi64 r11, var_state
    ldn r1, r11
    cmpi r1, 0
    brne w_eval_finish_unfinished
    ldi64 r11, var_interp_if_depth
    ldn r1, r11
    cmpi r1, 0
    brne w_eval_finish_unfinished
    ldi64 r11, var_cond_depth
    ldn r1, r11
    cmpi r1, 0
    brne w_eval_finish_unfinished
    ldi64 r11, var_cond_skip_type
    ldn r1, r11
    cmpi r1, 0
    brne w_eval_finish_unfinished
    ldi64 r11, var_quot_depth
    ldn r1, r11
    cmpi r1, 0
    brne w_eval_finish_unfinished
    ldi r1, 0
    br w_eval_finish_push
w_eval_finish_unfinished:
    ldi r1, 4
    ldi64 r11, var_eval_status
    str r11, r1
w_eval_finish_push:
    subi r14, 8
    str r14, r1
    ret.l

; EVALUATOR-RESET ( -- )
; Reset interpreter/compiler bookkeeping after the caller has rolled HERE
; and LATEST back to its transaction checkpoint.  The active EVALUATE depth
; belongs to the caller and is deliberately preserved: hosted tools commonly
; run inside a long-lived outer EVALUATE (for example DESK-RUN from autoexec).
; Diagnostics are retained so an error can still be presented after rollback.
w_evaluator_reset:
    ldi r1, 0
    ldi64 r11, var_state
    str r11, r1
    ldi64 r11, var_compile_active
    str r11, r1
    ldi64 r11, var_fsload_line
    str r11, r1
    ldi64 r11, var_interp_if_depth
    str r11, r1
    ldi64 r11, var_interp_if_start
    str r11, r1
    ldi64 r11, var_cond_depth
    str r11, r1
    ldi64 r11, var_cond_skip_type
    str r11, r1
    ldi64 r11, var_noname_flag
    str r11, r1
    ldi64 r11, var_noname_xt
    str r11, r1
    ldi64 r11, var_def_entry
    str r11, r1
    ldi64 r11, var_quot_depth
    str r11, r1
    ldi64 r11, var_leave_count
    str r11, r1
    ldi64 r11, var_leave_base
    str r11, r1
    ldi64 r11, var_jit_last_type
    str r11, r1
    ldi64 r11, var_jit_last_value
    str r11, r1
    ldi64 r11, var_jit_last_here
    str r11, r1
    ret.l

; Checked-evaluator diagnostic accessors.
w_eval_status:
    ldi64 r1, var_eval_status
    subi r14, 8
    str r14, r1
    ret.l

w_eval_line:
    ldi64 r1, var_eval_line
    subi r14, 8
    str r14, r1
    ret.l

w_eval_column:
    ldi64 r1, var_eval_column
    subi r14, 8
    str r14, r1
    ret.l

w_eval_depth:
    ldi64 r1, var_eval_depth
    subi r14, 8
    str r14, r1
    ret.l

w_eval_throw:
    ldi64 r1, var_eval_throw
    subi r14, 8
    str r14, r1
    ret.l

w_eval_token:
    ldi64 r1, eval_token_buffer
    subi r14, 8
    str r14, r1
    ldi64 r11, var_eval_token_len
    ldn r1, r11
    subi r14, 8
    str r14, r1
    ret.l

; COMPARE ( addr1 u1 addr2 u2 -- n ) compare two strings
w_compare:
    ldn r12, r14              ; u2
    addi r14, 8
    ldn r7, r14               ; addr2 → Rs
    addi r14, 8
    ldn r13, r14              ; u1
    addi r14, 8
    ldn r9, r14               ; addr1 → Rd
    ; R9=addr1 (Rd), R7=addr2 (Rs), R13=u1, R12=u2
    ; min(u1, u2) → R0
    cmp r13, r12
    brgt w_cmp_u2min
    mov r0, r13               ; u1 <= u2 → min = u1
    br w_cmp_do
w_cmp_u2min:
    mov r0, r12               ; u1 > u2 → min = u2
w_cmp_do:
    ; BCOMP: compare R0 bytes at Rd=R9 vs Rs=R7
    bcomp r9, r7              ; EXT.STRING: block compare
    brne w_cmp_mismatch        ; Z=0 → mismatch within prefix
    ; Prefix equal — compare lengths
    cmp r13, r12
    breq w_cmp_eq
    brcc w_cmp_lt              ; C=0 → u1 < u2
    br w_cmp_gt                ; u1 > u2
w_cmp_mismatch:
    ; G=1 → Rd[i] > Rs[i] → addr1[i] > addr2[i] → return 1
    brgt w_cmp_gt
w_cmp_lt:
    ldi r1, 0
    dec r1                    ; -1
    str r14, r1
    ret.l
w_cmp_gt:
    ldi r1, 1
    str r14, r1
    ret.l
w_cmp_eq:
    ldi r1, 0
    str r14, r1
    ret.l

; CHAR ( "name" -- c ) parse word, push first character
w_char:
    ldi64 r11, parse_word
    call.l r11
    cmpi r12, 0
    breq w_char_empty
    ld.b r1, r9
    subi r14, 8
    str r14, r1
    ret.l
w_char_empty:
    ldi r1, 0
    subi r14, 8
    str r14, r1
    ret.l

; [CHAR] (IMMEDIATE) -- compile literal of next char
w_bracket_char:
    ldi64 r11, parse_word
    call.l r11
    cmpi r12, 0
    breq w_bchar_empty
    ld.b r1, r9
    ldi64 r11, compile_literal
    call.l r11
w_bchar_empty:
    ret.l

; RECURSE (IMMEDIATE) -- compile call to current definition
w_recurse:
    ; If in :NONAME, use var_noname_xt instead of the named entry
    ldi64 r11, var_noname_flag
    ldn r11, r11
    cmpi r11, 0
    breq w_recurse_named
    ; :NONAME path: compile call to var_noname_xt
    ldi64 r11, var_noname_xt
    ldn r9, r11
    br w_recurse_emit
w_recurse_named:
    ; Named path: compile a call to the entry : began, which ; has not
    ; published yet
    ldi64 r11, var_def_entry
    ldn r9, r11
    cmpi r9, 0
    breq w_recurse_refuse
    ldi64 r11, entry_to_code
    call.l r11
w_recurse_emit:
    mov r1, r9
    ldi64 r11, compile_call
    call.l r11
    ret.l
w_recurse_refuse:
    ; No definition is open, as at the prompt or after ] alone, so there is
    ; nothing to call.  The report is the simulator's; compilation stops
    ; and the line ends, as after an undefined word.
    ldi64 r10, str_recurse_no_def
    ldi64 r11, print_str
    call.l r11
    ldi r1, 0
    ldi64 r11, var_state
    str r11, r1
    ldi64 r11, var_compile_active
    str r11, r1
    ldi64 r11, quit_keep_stack
    call.l r11                ; ends the line; never returns


; =====================================================================
;  [: (IMMEDIATE) — begin inline quotation
; =====================================================================
;  Compile-time: emits forward branch over quotation body, pushes
;  {quot_xt, fixup_addr, sentinel} onto data stack.
;  Sentinel = 0xDEAD0071 ("DEAD QUOT") for pairing validation.
w_quote_open:
    ; Guard: compile-only
    ldi64 r11, var_state
    ldn r11, r11
    cmpi r11, 0
    brne w_quote_open_ok
    ldi64 r10, str_compile_only
    ldi64 r11, print_str
    call.l r11
    ldi64 r11, quit_keep_stack
    call.l r11                ; ends the line; never returns
w_quote_open_ok:
    ; Emit unconditional forward branch: lbr <placeholder>
    ; LBR unconditional: opcode 0x40, then 16-bit BE offset
    ldi64 r11, var_here
    ldn r0, r11
    ldi r7, 3
    ldi64 r11, dict_preflight
    call.l r11
    ldi r7, 0x40
    st.b r0, r7
    inc r0
    ; Save fixup address (where offset bytes go)
    mov r9, r0                ; R9 = fixup_addr
    ; Write placeholder offset (0x0000)
    ldi r7, 0
    st.b r0, r7
    inc r0
    st.b r0, r7
    inc r0
    ; Update HERE — now points to start of quotation body
    ldi64 r11, var_here
    str r11, r0
    ; Push quot_xt (= current HERE = start of quotation body)
    subi r14, 8
    str r14, r0
    ; Push fixup_addr
    subi r14, 8
    str r14, r9
    ; Push sentinel (0xDEAD0071)
    ldi64 r1, 0xDEAD0071
    subi r14, 8
    str r14, r1
    ; Increment quotation depth
    ldi64 r11, var_quot_depth
    ldn r0, r11
    addi r0, 1
    str r11, r0
    ret.l

; =====================================================================
;  ;] (IMMEDIATE) — end inline quotation
; =====================================================================
;  Compile-time: pops {sentinel, fixup_addr, quot_xt}, validates
;  sentinel, compiles ret, resolves forward branch, compiles literal XT.
w_quote_close:
    ; Guard: compile-only
    ldi64 r11, var_state
    ldn r11, r11
    cmpi r11, 0
    brne w_quote_close_ok
    ldi64 r10, str_compile_only
    ldi64 r11, print_str
    call.l r11
    ldi64 r11, quit_keep_stack
    call.l r11                ; ends the line; never returns
w_quote_close_ok:
    ; Guard: must be inside a [: ... ;] quotation before popping its sentinel
    ldi64 r11, var_quot_depth
    ldn r1, r11
    cmpi r1, 0
    breq w_quote_close_mismatch
    ; Pop sentinel and validate
    ldn r1, r14
    addi r14, 8
    ldi64 r11, 0xDEAD0071
    cmp r1, r11
    breq w_quote_close_sentinel_ok
w_quote_close_mismatch:
    ldi64 r10, str_quot_mismatch
    ldi64 r11, print_str
    call.l r11
    ldi64 r11, quit_keep_stack
    call.l r11                ; ends the line; never returns
w_quote_close_sentinel_ok:
    ; Pop fixup_addr
    ldn r9, r14               ; R9 = fixup_addr
    addi r14, 8
    ; Pop quot_xt
    ldn r13, r14              ; R13 = quot_xt (safe across calls)
    addi r14, 8
    ; Compile ret.l (end quotation body)
    ldi64 r11, compile_ret
    call.l r11
    ; Resolve forward branch: offset = HERE - (fixup_addr + 2)
    ldi64 r11, var_here
    ldn r0, r11               ; R0 = HERE (target)
    mov r1, r0
    sub r1, r9                ; R1 = HERE - fixup_addr
    subi r1, 2                ; R1 = HERE - (fixup_addr + 2)
    ; Range check
    ldi64 r11, check_branch16
    call.l r11
    ; Patch 16-bit big-endian offset at fixup_addr
    mov r7, r1
    lsri r7, 8
    st.b r9, r7               ; high byte
    inc r9
    st.b r9, r1               ; low byte
    ; Compile literal pushing quot_xt into enclosing word
    mov r1, r13
    ldi64 r11, compile_literal
    call.l r11
    ; Decrement quotation depth
    ldi64 r11, var_quot_depth
    ldn r0, r11
    subi r0, 1
    str r11, r0
    ret.l


; =====================================================================
;  Phase 1C — VALUE/TO, POSTPONE, 2>R/2R>/2R@, DOES>
; =====================================================================

; VALUE ( x "name" -- )
;   Like VARIABLE but at runtime pushes the *contents* of the data cell.
;   Trampoline (19 bytes):
;     ldi64 r1, <data_addr>   F0 60 10 + 8 bytes = 11
;     ldn r1, r1              50 11                = 2
;     subi r14, 8             67 E0 08             = 3
;     str r14, r1             54 E1                = 2
;     ret.l                   0E                   = 1
;   data_addr = code_start + 19
w_value:
    ; Get initial value from stack
    ldn r10, r14              ; x → R10 (safe across parse_word)
    addi r14, 8
    ; Parse name
    ldi64 r11, parse_word
    call.l r11
    cmpi r12, 0
    lbreq w_colon_err
    ldi64 r0, 128
    cmp r12, r0
    lbrcs w_name_too_long

    ; Build dictionary entry header at HERE
    ldi64 r11, var_here
    ldn r0, r11               ; R0 = HERE
    mov r7, r12
    addi r7, 36                ; header (9+name) + code (19) + cell (8)
    ldi64 r11, dict_preflight
    call.l r11
    mov r13, r0               ; save entry start

    ; Link
    ldi64 r11, var_latest
    ldn r1, r11
    str r0, r1
    addi r0, 8

    ; Flags+len
    st.b r0, r12
    inc r0

    ; Copy name
    ldi r1, 0
w_val_copy:
    cmp r1, r12
    breq w_val_name_done
    mov r7, r9
    add r7, r1
    ld.b r7, r7
    st.b r0, r7
    inc r0
    inc r1
    br w_val_copy
w_val_name_done:
    ; data_addr = R0 + 19
    mov r1, r0
    addi r1, 19

    ; ldi64 r1, <data_addr>: F0 60 10 + 8 bytes LE
    sex  r0                   ; R(X) = HERE for STXI chain
    ldi r7, 0xF0
    glo r7
    stxi
    ldi r7, 0x60
    glo r7
    stxi
    ldi r7, 0x10
    glo r7
    stxi
    ; 8 bytes of data_addr (R1) via GLO/GHI
    glo  r1                   ; D ← R1[7:0]
    stxi                      ; byte 0
    ghi  r1                   ; D ← R1[15:8]
    stxi                      ; byte 1
    mov  r7, r1
    lsri r7, 8
    lsri r7, 8
    glo  r7                   ; D ← R1[23:16]
    stxi                      ; byte 2
    ghi  r7                   ; D ← R1[31:24]
    stxi                      ; byte 3
    lsri r7, 8
    lsri r7, 8
    glo  r7                   ; D ← R1[39:32]
    stxi                      ; byte 4
    ghi  r7                   ; D ← R1[47:40]
    stxi                      ; byte 5
    lsri r7, 8
    lsri r7, 8
    glo  r7                   ; D ← R1[55:48]
    stxi                      ; byte 6
    ghi  r7                   ; D ← R1[63:56]
    stxi                      ; byte 7
    ; ldn r1, r1: 50 11
    ldi r7, 0x50
    glo r7
    stxi
    ldi r7, 0x11
    glo r7
    stxi
    ; subi r14, 8: 67 E0 08
    ldi r7, 0x67
    glo r7
    stxi
    ldi r7, 0xE0
    glo r7
    stxi
    ldi r7, 0x08
    glo r7
    stxi
    ; str r14, r1: 54 E1
    ldi r7, 0x54
    glo r7
    stxi
    ldi r7, 0xE1
    glo r7
    stxi
    ; ret.l: 0E
    ldi r7, 0x0E
    glo r7
    stxi
    sex  r2                   ; restore XSEL
    ; Now R0 = data cell address. Initialize to x (R10).
    str r0, r10
    addi r0, 8
    ; Update HERE and LATEST
    ldi64 r11, var_here
    str r11, r0
    ldi64 r11, dict_publication_begin
    call.l r11
    ldi64 r11, var_latest
    str r11, r13
    ; ---- DFIND cache: seed new entry (R13 = entry start → R1) ----
    mov r1, r13
    ldi64 r11, dict_cache_seed
    call.l r11
    ; --- reloc tracking: the ldi64 immediate naming the data cell, at
    ; code+3 = HERE-24, moves with an image as CREATE's does ---
    ldi64 r11, var_here
    ldn r1, r11
    subi r1, 24
    ldi64 r11, reloc_record
    call.l r11
    ldi64 r11, dict_index_notify
    call.l r11
    ret.l

; TO and POSTPONE lie further from interp_undefined than a 16-bit branch
; reaches, so an undefined name reaches it through this call, which never
; returns: interp_undefined prints the name and ends the line.
far_interp_undefined:
    ldi64 r11, interp_undefined
    call.l r11

; TO ( x "name" -- )  [IMMEDIATE]
;   Stores x into the data field of a VALUE word.
;   Extracts data_addr from the ldi64 immediate at code+3.
;   State-smart: interpret → store directly; compile → emit inline store.
;   A word that VALUE did not make is refused before x is taken, with the
;   simulator's message, and the line ends as QUIT ends it.
w_to:
    ; Parse next word
    ldi64 r11, parse_word
    call.l r11
    cmpi r12, 0
    lbreq w_colon_err

    ; Find in dictionary
    ldi64 r11, find_word
    call.l r11
    cmpi r9, 0
    lbreq far_interp_undefined
    mov r13, r9               ; the entry, for a refusal's report

    ; entry_to_code → R9 = code addr
    ldi64 r11, entry_to_code
    call.l r11

    ; Only VALUE's code has VALUE's 19-byte shape (to_value_shape) and an
    ; immediate naming the cell that follows it, checked below.
    ldi64 r12, to_value_shape
w_to_shape:
    ld.b r0, r12              ; offset, or 0xFF at the end
    ldi r1, 0xFF
    cmp r0, r1
    lbreq w_to_shape_ok
    mov r11, r9
    add r11, r0
    ld.b r1, r11
    inc r12
    ld.b r0, r12              ; the byte VALUE puts there
    inc r12
    cmp r0, r1
    lbrne w_to_refuse
    lbr w_to_shape
w_to_shape_ok:

    ; Extract data_addr from ldi64 immediate at code+3
    ; The trampoline starts with: F0 60 10 <8-byte LE addr>
    ; So data_addr = 8-byte LE at R9+3
    mov r11, r9
    addi r11, 3
    ; Read 8 bytes LE into R10
    ld.b r10, r11
    inc r11
    ld.b r0, r11
    lsli r0, 8
    or r10, r0
    inc r11
    ld.b r0, r11
    lsli r0, 8
    lsli r0, 8
    or r10, r0
    inc r11
    ld.b r0, r11
    lsli r0, 8
    lsli r0, 8
    lsli r0, 8
    or r10, r0
    inc r11
    ld.b r0, r11
    lsli r0, 8
    lsli r0, 8
    lsli r0, 8
    lsli r0, 8
    or r10, r0
    inc r11
    ld.b r0, r11
    lsli r0, 8
    lsli r0, 8
    lsli r0, 8
    lsli r0, 8
    lsli r0, 8
    or r10, r0
    inc r11
    ld.b r0, r11
    lsli r0, 8
    lsli r0, 8
    lsli r0, 8
    lsli r0, 8
    lsli r0, 8
    lsli r0, 8
    or r10, r0
    inc r11
    ld.b r0, r11
    lsli r0, 8
    lsli r0, 8
    lsli r0, 8
    lsli r0, 8
    lsli r0, 8
    lsli r0, 8
    lsli r0, 8
    or r10, r0
    ; R10 = data_addr, which for a VALUE is the cell after its code
    mov r0, r9
    addi r0, 19
    cmp r0, r10
    lbrne w_to_refuse

    ; Check STATE
    ldi64 r11, var_state
    ldn r0, r11
    cmpi r0, 0
    brne w_to_compile

    ; --- Interpret mode: store TOS at data_addr ---
    ldn r1, r14
    addi r14, 8
    str r10, r1
    ret.l

w_to_compile:
    ; --- Compile mode: emit inline code ---
    ; Emit: ldn r1, r14      (50 1E)     = 2 bytes (pop TOS)
    ;       addi r14, 8      (62 E0 08)  = 3 bytes
    ;       ldi64 r11, <da>  (F0 60 B0 + 8 bytes) = 11 bytes
    ;       str r11, r1      (54 B1)     = 2 bytes
    ; Total = 18 bytes
    ldi r1, 0x50
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x1E
    ldi64 r11, compile_byte
    call.l r11
    ; addi r14, 8
    ldi r1, 0x62
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0xE0
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x08
    ldi64 r11, compile_byte
    call.l r11
    ; ldi64 r11, <data_addr>  — R10 holds data_addr
    ldi r1, 0xF0
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x60
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0xB0
    ldi64 r11, compile_byte
    call.l r11
    ; 8 bytes of R10 LE
    mov r1, r10
    andi r1, 0xFF
    ldi64 r11, compile_byte
    call.l r11
    mov r1, r10
    lsri r1, 8
    andi r1, 0xFF
    ldi64 r11, compile_byte
    call.l r11
    mov r1, r10
    lsri r1, 8
    lsri r1, 8
    andi r1, 0xFF
    ldi64 r11, compile_byte
    call.l r11
    mov r1, r10
    lsri r1, 8
    lsri r1, 8
    lsri r1, 8
    andi r1, 0xFF
    ldi64 r11, compile_byte
    call.l r11
    mov r1, r10
    lsri r1, 8
    lsri r1, 8
    lsri r1, 8
    lsri r1, 8
    andi r1, 0xFF
    ldi64 r11, compile_byte
    call.l r11
    mov r1, r10
    lsri r1, 8
    lsri r1, 8
    lsri r1, 8
    lsri r1, 8
    lsri r1, 8
    andi r1, 0xFF
    ldi64 r11, compile_byte
    call.l r11
    mov r1, r10
    lsri r1, 8
    lsri r1, 8
    lsri r1, 8
    lsri r1, 8
    lsri r1, 8
    lsri r1, 8
    andi r1, 0xFF
    ldi64 r11, compile_byte
    call.l r11
    mov r1, r10
    lsri r1, 8
    lsri r1, 8
    lsri r1, 8
    lsri r1, 8
    lsri r1, 8
    lsri r1, 8
    lsri r1, 8
    andi r1, 0xFF
    ldi64 r11, compile_byte
    call.l r11
    ; --- reloc tracking: the cell address just emitted, at HERE-8 ---
    ldi64 r11, var_here
    ldn r1, r11
    subi r1, 8
    ldi64 r11, reloc_record
    call.l r11
    ; str r11, r1: 54 B1
    ldi r1, 0x54
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0xB1
    ldi64 r11, compile_byte
    call.l r11
    ret.l

; TO met a word that VALUE did not make (R13 = its entry).  Without this
; refusal TO took the immediate at code+3 of any word as a cell address, so
; `x TO K` wrote x to the address a CONSTANT K held.  The report is the
; simulator's: "TO requires a VALUE target, got NAME".  x stays on the
; stack.  As after an undefined word, compilation stops and the line ends.
w_to_refuse:
    ldi64 r10, str_to_not_value
    ldi64 r11, print_str
    call.l r11
    mov r9, r13
    addi r9, 8
    ld.b r12, r9
    andi r12, 0x7F
    inc r9
    ldi64 r11, print_counted
    call.l r11
    ldi64 r11, print_crlf
    call.l r11
    ldi r1, 0
    ldi64 r11, var_state
    str r11, r1
    ldi64 r11, var_compile_active
    str r11, r1
    ldi64 r11, var_def_entry
    str r11, r1
    ldi64 r11, quit_keep_stack
    call.l r11                ; ends the line; never returns

; The bytes every VALUE's code has, as (offset, byte) pairs ending at 0xFF:
;   F0 60 10 <data address>   ldi64 r1, <cell after the code>
;   50 11                     ldn r1, r1
;   67 E0 08 54 E1            subi r14, 8; str r14, r1
;   0E                        ret.l
to_value_shape:
    .db 0, 0xF0, 1, 0x60, 2, 0x10
    .db 11, 0x50, 12, 0x11, 13, 0x67, 14, 0xE0, 15, 0x08, 16, 0x54, 17, 0xE1
    .db 18, 0x0E
    .db 0xFF

; POSTPONE ( "name" -- )  [IMMEDIATE]
;   If name is IMMEDIATE: compile a call to it (normal compile).
;   If name is NOT IMMEDIATE: compile code that at runtime compiles a call.
;   For non-immediate: compile_literal(code_addr) then compile_call(postpone_helper)
;   postpone_helper pops code_addr from stack into R1 and calls compile_call.
w_postpone:
    ; Parse next word
    ldi64 r11, parse_word
    call.l r11
    cmpi r12, 0
    lbreq w_colon_err

    ; Find in dictionary
    ldi64 r11, find_word
    call.l r11
    ; R9 = entry (0 = not found), R1 = flags byte
    cmpi r9, 0
    lbreq far_interp_undefined

    mov r10, r1               ; save flags in R10
    ; entry_to_code → R9 = code addr
    ldi64 r11, entry_to_code
    call.l r11
    ; R9 = code addr

    ; Check IMMEDIATE flag
    mov r0, r10
    andi r0, 0x80
    brne w_postpone_imm

    ; Non-IMMEDIATE: compile code to compile a call at runtime
    ; Step 1: compile_literal(code_addr) — pushes code_addr onto stack at runtime
    mov r1, r9
    ldi64 r11, compile_literal
    call.l r11
    ; --- reloc tracking: the XT literal's immediate, at HERE-13, as ['] ---
    ldi64 r11, var_here
    ldn r1, r11
    subi r1, 13
    ldi64 r11, reloc_record
    call.l r11
    ; Step 2: compile_call(postpone_helper) — calls helper that does the compile
    ldi64 r1, postpone_helper
    ldi64 r11, compile_call
    call.l r11
    ret.l

w_postpone_imm:
    ; IMMEDIATE word: just compile a call to it
    mov r1, r9
    ldi64 r11, compile_call
    call.l r11
    ret.l

; postpone_helper: runtime helper for POSTPONE of non-immediate words.
;   Pops code_addr from data stack, compiles a call to it.
postpone_helper:
    ldn r1, r14
    addi r14, 8
    ldi64 r11, compile_call
    call.l r11
    ret.l

; =====================================================================
;  Conditional Compilation — [IF] [ELSE] [THEN] [DEFINED] [UNDEFINED]
; =====================================================================
;
;  ANS Forth TOOLS EXT conditional-compilation words.
;
;  [IF]   ( flag -- )  If flag is false, skip input until matching
;                        [ELSE] or [THEN].  Nesting is tracked.
;  [ELSE] ( -- )        If currently executing, skip to [THEN].
;                        If reached while skipping, handled by [IF].
;  [THEN] ( -- )        No-op when executing; terminates a skip block.
;  [DEFINED] <name> ( -- flag )  True if <name> is found in the dictionary.
;  [UNDEFINED] <name> ( -- flag )  True if <name> is NOT found.
;
;  Usage example:
;    [DEFINED] TILES [IF]
;      : DRAW  ... tile-engine drawing ... ;
;    [ELSE]
;      : DRAW  ... software fallback ... ;
;    [THEN]
;
;    1 CONSTANT HAS-NIC
;    HAS-NIC [IF]
;      : NET-INIT  ... initialise NIC ... ;
;    [THEN]

; [DEFINED] <name> ( -- flag )
;   Parse next word, search dictionary.  Push -1 if found, 0 otherwise.
w_defined:
    ldi64 r11, parse_word
    call.l r11
    ; R9=word addr, R12=length
    cmpi r12, 0
    breq w_defined_false      ; no name → false
    ldi64 r11, find_word
    call.l r11
    ; R9 = entry (0 = not found)
    cmpi r9, 0
    breq w_defined_false
    ; Found
    ldi r1, 0
    dec r1                    ; -1 (TRUE)
    subi r14, 8
    str r14, r1
    ret.l
w_defined_false:
    ldi r1, 0
    subi r14, 8
    str r14, r1
    ret.l

; [UNDEFINED] <name> ( -- flag )
;   Parse next word, search dictionary.  Push -1 if NOT found, 0 otherwise.
w_undefined:
    ldi64 r11, parse_word
    call.l r11
    cmpi r12, 0
    breq w_undef_true         ; no name → treat as undefined
    ldi64 r11, find_word
    call.l r11
    cmpi r9, 0
    breq w_undef_true
    ; Found → not undefined
    ldi r1, 0
    subi r14, 8
    str r14, r1
    ret.l
w_undef_true:
    ldi r1, 0
    dec r1                    ; -1 (TRUE)
    subi r14, 8
    str r14, r1
    ret.l

; [IF] ( flag -- )  IMMEDIATE
;   If TOS is non-zero, continue executing normally.
;   If TOS is zero, skip input tokens until a matching [ELSE] or [THEN],
;   correctly handling nested [IF]…[THEN] blocks.
w_cond_if:
    ldn r1, r14
    addi r14, 8               ; pop flag
    cmpi r1, 0
    lbrne w_cond_if_true
    ; Flag is false — enter skip mode.
    ; We need to scan tokens until we find a matching [ELSE] or [THEN],
    ; counting nested [IF] depths.
    ; Depth is kept in var_cond_depth (not a register — R10 is clobbered
    ; by print_str and other BIOS routines).
    ldi64 r11, var_cond_depth
    ldi r1, 1
    str r11, r1               ; depth = 1
    ldi64 r11, var_cond_skip_type
    str r11, r1               ; skip_type = 1 (IF-skip)
    ldi r1, 1
    ldi64 r11, tokrec_note_skip
    call.l r11
w_cond_skip_loop:
    ldi64 r11, parse_word
    call.l r11
    ; R9=word addr, R12=length  (0 = end of line)
    cmpi r12, 0
    lbreq w_cond_skip_eol
    ; Check for [IF] (4 chars)
    cmpi r12, 4
    brne w_cond_skip_not_if
    ldi64 r11, str_cond_if
    ldi64 r13, cond_str_cmp
    call.l r13
    cmpi r0, 1
    brne w_cond_skip_not_if
    ; Nested [IF] — increment depth
    ldi64 r11, var_cond_depth
    ldn r1, r11
    addi r1, 1
    str r11, r1
    lbr w_cond_skip_loop
w_cond_skip_not_if:
    ; Check for [ELSE] (6 chars)
    cmpi r12, 6
    brne w_cond_skip_not_else
    ldi64 r11, str_cond_else
    ldi64 r13, cond_str_cmp
    call.l r13
    cmpi r0, 1
    brne w_cond_skip_not_else
    ; [ELSE] at depth 1 → stop skipping (execute the ELSE branch)
    ldi64 r11, var_cond_depth
    ldn r1, r11
    cmpi r1, 1
    lbrne w_cond_skip_loop     ; deeper nesting, keep skipping
    ; Matched — done skipping.  Zero both skip vars.
    ldi r1, 0
    str r11, r1               ; var_cond_depth = 0
    ldi64 r11, var_cond_skip_type
    str r11, r1               ; var_cond_skip_type = 0
    ldi r1, 2
    ldi64 r11, tokrec_note_skip
    call.l r11
    ret.l
w_cond_skip_not_else:
    ; Check for [THEN] (6 chars)
    cmpi r12, 6
    lbrne w_cond_skip_loop     ; not a keyword we care about
    ldi64 r11, str_cond_then
    ldi64 r13, cond_str_cmp
    call.l r13
    cmpi r0, 1
    lbrne w_cond_skip_loop
    ; [THEN] — decrement depth
    ldi64 r11, var_cond_depth
    ldn r1, r11
    subi r1, 1
    str r11, r1
    cmpi r1, 0
    lbrne w_cond_skip_loop     ; still nested
    ; depth==0 — done skipping.  Zero skip_type.
    ldi64 r11, var_cond_skip_type
    str r11, r1               ; var_cond_skip_type = 0 (r1 is 0)
    ldi r1, 2
    ldi64 r11, tokrec_note_skip
    call.l r11
    ret.l
w_cond_skip_eol:
    ; End of line while skipping.
    ; If inside EVALUATE (e.g. FSLOAD), return instead of reading UART.
    ; var_cond_depth and var_cond_skip_type remain set so EVALUATE can
    ; resume the skip on the next line.
    ldi64 r11, var_eval_depth
    ldn r1, r11
    cmpi r1, 0
    brne w_cond_skip_eol_eval
    ; Interactive / top-level — read next line from UART as before
    ldi64 r11, read_line
    call.l r11
    ldi r1, 0
    ldi64 r11, var_to_in
    str r11, r1               ; >IN = 0
    lbr w_cond_skip_loop
w_cond_skip_eol_eval:
    ; Inside EVALUATE — return to let caller feed next line
    ret.l
w_cond_if_true:
    ; Flag is true — just continue (tokens execute normally)
    ret.l

; [ELSE] ( -- )  IMMEDIATE
;   When reached during normal execution (i.e. the [IF] branch was taken),
;   skip everything until matching [THEN].
w_cond_else:
    ldi64 r11, var_cond_depth
    ldi r1, 1
    str r11, r1               ; depth = 1
    ldi r1, 2
    ldi64 r11, var_cond_skip_type
    str r11, r1               ; skip_type = 2 (ELSE-skip)
    ldi r1, 1
    ldi64 r11, tokrec_note_skip
    call.l r11
w_cond_else_skip:
    ldi64 r11, parse_word
    call.l r11
    cmpi r12, 0
    lbreq w_cond_else_eol
    ; Check for [IF] (4 chars)
    cmpi r12, 4
    brne w_cond_else_not_if
    ldi64 r11, str_cond_if
    ldi64 r13, cond_str_cmp
    call.l r13
    cmpi r0, 1
    brne w_cond_else_not_if
    ldi64 r11, var_cond_depth
    ldn r1, r11
    addi r1, 1
    str r11, r1
    lbr w_cond_else_skip
w_cond_else_not_if:
    ; Check for [THEN] (6 chars)
    cmpi r12, 6
    lbrne w_cond_else_skip
    ldi64 r11, str_cond_then
    ldi64 r13, cond_str_cmp
    call.l r13
    cmpi r0, 1
    lbrne w_cond_else_skip
    ldi64 r11, var_cond_depth
    ldn r1, r11
    subi r1, 1
    str r11, r1
    cmpi r1, 0
    lbrne w_cond_else_skip
    ; depth==0 — done.  Zero skip_type.
    ldi64 r11, var_cond_skip_type
    str r11, r1               ; var_cond_skip_type = 0 (r1 is 0)
    ldi r1, 2
    ldi64 r11, tokrec_note_skip
    call.l r11
    ret.l
w_cond_else_eol:
    ; If inside EVALUATE, return instead of reading UART.
    ldi64 r11, var_eval_depth
    ldn r1, r11
    cmpi r1, 0
    brne w_cond_else_eol_eval
    ; Interactive — read from UART
    ldi64 r11, read_line
    call.l r11
    ldi r1, 0
    ldi64 r11, var_to_in
    str r11, r1
    lbr w_cond_else_skip
w_cond_else_eol_eval:
    ; Inside EVALUATE — return to let caller feed next line
    ret.l

; [THEN] ( -- )  IMMEDIATE
;   No-op — just a marker.  The skipping logic in [IF]/[ELSE] handles it.
w_cond_then:
    ret.l

; --- helper: case-insensitive compare R9(len R12) vs string at R11 ---
;   Returns R0 = 1 if match, 0 if not.
;   Clobbers R0, R1, R7, R13 is used as call target so save/restore.
cond_str_cmp:
    ldi r1, 0                 ; index
cond_cmp_loop:
    cmp r1, r12
    breq cond_cmp_hit
    ; char from parsed word
    mov r0, r9
    add r0, r1
    ld.b r0, r0
    ; to upper
    cmpi r0, 0x61
    brcc cond_eu1
    cmpi r0, 0x7B
    brcs cond_eu1
    subi r0, 0x20
cond_eu1:
    ; char from reference string
    mov r7, r11
    add r7, r1
    ld.b r7, r7
    cmp r0, r7
    brne cond_cmp_miss
    inc r1
    br cond_cmp_loop
cond_cmp_hit:
    ldi r0, 1
    ret.l
cond_cmp_miss:
    ldi r0, 0
    ret.l

; Reference strings for keyword matching (uppercase, no null needed)
str_cond_if:
    .ascii "[IF]"
str_cond_else:
    .ascii "[ELSE]"
str_cond_then:
    .ascii "[THEN]"

; 2>R (IMMEDIATE) — compile inline: pop two from data stack, push to return stack
;   Emits:  ldn r1, r14      (50 1E)     — x2 (top)
;           addi r14, 8      (62 E0 08)
;           ldn r0, r14      (50 0E)     — x1
;           addi r14, 8      (62 E0 08)
;           subi r15, 8      (67 F0 08)  — push x1 first (deeper)
;           str r15, r0      (54 F0)
;           subi r15, 8      (67 F0 08)  — push x2 on top
;           str r15, r1      (54 F1)
;   Total = 20 bytes
w_2to_r:
    ; ldn r1, r14: 50 1E
    ldi r1, 0x50
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x1E
    ldi64 r11, compile_byte
    call.l r11
    ; addi r14, 8: 62 E0 08
    ldi r1, 0x62
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0xE0
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x08
    ldi64 r11, compile_byte
    call.l r11
    ; ldn r0, r14: 50 0E
    ldi r1, 0x50
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x0E
    ldi64 r11, compile_byte
    call.l r11
    ; addi r14, 8: 62 E0 08
    ldi r1, 0x62
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0xE0
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x08
    ldi64 r11, compile_byte
    call.l r11
    ; subi r15, 8: 67 F0 08
    ldi r1, 0x67
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0xF0
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x08
    ldi64 r11, compile_byte
    call.l r11
    ; str r15, r0: 54 F0
    ldi r1, 0x54
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0xF0
    ldi64 r11, compile_byte
    call.l r11
    ; subi r15, 8: 67 F0 08
    ldi r1, 0x67
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0xF0
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x08
    ldi64 r11, compile_byte
    call.l r11
    ; str r15, r1: 54 F1
    ldi r1, 0x54
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0xF1
    ldi64 r11, compile_byte
    call.l r11
    ret.l

; 2R> (IMMEDIATE) — compile inline: pop two from return stack, push to data stack
;   Emits:  ldn r1, r15      (50 1F)     — x2 (top of RSP)
;           addi r15, 8      (62 F0 08)
;           ldn r0, r15      (50 0F)     — x1
;           addi r15, 8      (62 F0 08)
;           subi r14, 8      (67 E0 08)  — push x1 first (deeper)
;           str r14, r0      (54 E0)
;           subi r14, 8      (67 E0 08)  — push x2 on top
;           str r14, r1      (54 E1)
;   Total = 20 bytes
w_2r_from:
    ; ldn r1, r15: 50 1F
    ldi r1, 0x50
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x1F
    ldi64 r11, compile_byte
    call.l r11
    ; addi r15, 8: 62 F0 08
    ldi r1, 0x62
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0xF0
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x08
    ldi64 r11, compile_byte
    call.l r11
    ; ldn r0, r15: 50 0F
    ldi r1, 0x50
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x0F
    ldi64 r11, compile_byte
    call.l r11
    ; addi r15, 8: 62 F0 08
    ldi r1, 0x62
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0xF0
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x08
    ldi64 r11, compile_byte
    call.l r11
    ; subi r14, 8: 67 E0 08
    ldi r1, 0x67
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0xE0
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x08
    ldi64 r11, compile_byte
    call.l r11
    ; str r14, r0: 54 E0
    ldi r1, 0x54
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0xE0
    ldi64 r11, compile_byte
    call.l r11
    ; subi r14, 8: 67 E0 08
    ldi r1, 0x67
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0xE0
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x08
    ldi64 r11, compile_byte
    call.l r11
    ; str r14, r1: 54 E1
    ldi r1, 0x54
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0xE1
    ldi64 r11, compile_byte
    call.l r11
    ret.l

; 2R@ (IMMEDIATE) — compile inline: copy two from return stack, push to data stack
;   Emits:  ldn r0, r15      (50 0F)     — x2 (top of RSP)
;           mov r1, r15      (78 1F)
;           addi r1, 8       (62 10 08)
;           ldn r1, r1       (50 11)     — x1
;           subi r14, 8      (67 E0 08)  — push x1 first (deeper)
;           str r14, r1      (54 E1)
;           subi r14, 8      (67 E0 08)  — push x2 on top
;           str r14, r0      (54 E0)
;   Total = 19 bytes
w_2r_fetch:
    ; ldn r0, r15: 50 0F
    ldi r1, 0x50
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x0F
    ldi64 r11, compile_byte
    call.l r11
    ; mov r1, r15: 78 1F
    ldi r1, 0x78
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x1F
    ldi64 r11, compile_byte
    call.l r11
    ; addi r1, 8: 62 10 08
    ldi r1, 0x62
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x10
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x08
    ldi64 r11, compile_byte
    call.l r11
    ; ldn r1, r1: 50 11
    ldi r1, 0x50
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x11
    ldi64 r11, compile_byte
    call.l r11
    ; subi r14, 8: 67 E0 08
    ldi r1, 0x67
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0xE0
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x08
    ldi64 r11, compile_byte
    call.l r11
    ; str r14, r1: 54 E1
    ldi r1, 0x54
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0xE1
    ldi64 r11, compile_byte
    call.l r11
    ; subi r14, 8: 67 E0 08
    ldi r1, 0x67
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0xE0
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x08
    ldi64 r11, compile_byte
    call.l r11
    ; str r14, r0: 54 E0
    ldi r1, 0x54
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0xE0
    ldi64 r11, compile_byte
    call.l r11
    ret.l

; DOES> (IMMEDIATE) — CREATE…DOES> defining pattern
;   At compile time: emits call to does_runtime, then ret.l.
;   The code after the ret.l is the DOES> body.
;   At runtime (when the defining word executes): does_runtime patches
;   the most recently CREATEd word's trampoline.
;
;   CREATE emits a 30-byte trampoline (with 14-byte DOES> slot):
;     offset 0-10:  ldi64 r1, <data_addr>   (11 bytes)
;     offset 11-13: subi r14, 8             (3 bytes)
;     offset 14-15: str r14, r1             (2 bytes)
;     offset 16:    ret.l                   (1 byte) ← DOES> overwrites here
;     offset 17-29: padding                 (13 bytes)
;     data field starts at offset 30
;
;   DOES> patches offset 16-29 with:
;     ldi64 r11, <does_body>  (11 bytes)
;     call.l r11              (2 bytes)
;     ret.l                   (1 byte)
w_does:
    ; Compile call to does_runtime
    ldi64 r1, does_runtime
    ldi64 r11, compile_call
    call.l r11
    ; Compile ret.l — ends the defining word's runtime
    ldi64 r11, compile_ret
    call.l r11
    ; The code compiled AFTER this point (by ; and friends) becomes the DOES> body.
    ; Actually we need to NOT compile ret.l here for the DOES> body to follow...
    ; Wait — the DOES> body is compiled by the outer interpreter after we return.
    ; But we just compiled ret.l, so the defining word ends here.
    ; The DOES> body code address = HERE (right after the ret.l we just compiled).
    ; When the defining word runs, does_runtime reads the return address
    ; (which points past the call to does_runtime, i.e. to the ret.l),
    ; then does_body = ret.l_addr + 1 = the DOES> body code.
    ret.l

; does_runtime: runtime helper for DOES>
;   Called when the defining word executes. The return address on RSP points
;   to the byte after the compile_call to does_runtime, which is the
;   compile_ret byte (ret.l = 0E, 1 byte).  So:
;     does_body = return_addr + 1
;   Patches LATEST (the most recently CREATEd word) trampoline at offset 16.
; --- dictionary header so binimg can resolve compile_call references ---
d_does_runtime:
    .dq d_squote_runtime
    .db 7
    .ascii "(DOES>)"
does_runtime:
    ; Get return address from RSP (the call.l pushed it)
    ldn r10, r15              ; R10 = return address (points to ret.l)
    ; does_body = R10 + 1 (skip compile_ret's ret.l)
    mov r13, r10
    addi r13, 1               ; R13 = does_body address

    ; Get LATEST entry → code addr
    ldi64 r11, var_latest
    ldn r9, r11
    ldi64 r11, entry_to_code
    call.l r11
    ; R9 = code_start of the CREATEd word

    ; Patch offset 16-29 of the trampoline
    ; offset 16: ldi64 r11, <does_body> = F0 60 B0 + 8 bytes LE
    mov r0, r9
    addi r0, 16
    sex  r0                   ; R(X) = patch destination for STXI chain
    ldi r7, 0xF0
    glo r7
    stxi
    ldi r7, 0x60
    glo r7
    stxi
    ldi r7, 0xB0
    glo r7
    stxi
    ; 8 bytes of does_body addr (R13) via GLO/GHI
    glo  r13                  ; D ← R13[7:0]
    stxi                      ; byte 0
    ghi  r13                  ; D ← R13[15:8]
    stxi                      ; byte 1
    mov  r7, r13
    lsri r7, 8
    lsri r7, 8
    glo  r7                   ; D ← R13[23:16]
    stxi                      ; byte 2
    ghi  r7                   ; D ← R13[31:24]
    stxi                      ; byte 3
    lsri r7, 8
    lsri r7, 8
    glo  r7                   ; D ← R13[39:32]
    stxi                      ; byte 4
    ghi  r7                   ; D ← R13[47:40]
    stxi                      ; byte 5
    lsri r7, 8
    lsri r7, 8
    glo  r7                   ; D ← R13[55:48]
    stxi                      ; byte 6
    ghi  r7                   ; D ← R13[63:56]
    stxi                      ; byte 7
    ; call.l r11: 0D 0B
    ldi r7, 0x0D
    glo r7
    stxi
    ldi r7, 0x0B
    glo r7
    stxi
    ; ret.l: 0E
    ldi r7, 0x0E
    glo r7
    stxi
    sex  r2                   ; restore XSEL

    ; --- reloc tracking: immediate is at code_start + 19 ---
    mov r1, r9
    addi r1, 19
    ldi64 r11, reloc_record
    call.l r11

    ; Return from the defining word (does_runtime was called, so just ret.l)
    ; The ret.l we return to is the one we're pointing at (R10), which exits
    ; the defining word.
    ret.l


; =====================================================================
;  Phase 1D — >NUMBER, QUIT
; =====================================================================

; >NUMBER ( ud addr len -- ud' addr' len' )
;   ANS Forth >NUMBER. Converts characters to digits using BASE.
;   ud is a double-cell accumulator (low cell deeper, high cell on top).
;   Processes from addr for len characters, stopping at first non-digit.
;   Returns updated accumulator, advanced addr, and remaining length.
;
;   Stack: ( ud_lo ud_hi addr len -- ud_lo' ud_hi' addr' len' )
;   We simplify: treat ud as a single 64-bit value (ignore the double-cell
;   distinction since our cells are 64-bit).
;
;   Algorithm per char c at addr:
;     digit = char_to_digit(c, BASE)
;     if digit >= BASE → stop
;     ud = ud * BASE + digit
;     addr++, len--
w_to_number:
    ; Stack: DSP+24=ud_lo, DSP+16=ud_hi, DSP+8=addr, DSP+0=len
    ldn r12, r14              ; len
    mov r11, r14
    addi r11, 8
    ldn r9, r11               ; addr
    mov r11, r14
    addi r11, 16
    ldn r1, r11               ; ud_hi (we'll use as accumulator)
    ; We treat (ud_lo, ud_hi) as single value, using ud_hi only.
    ; For ANS compat with 64-bit cells, this is fine.

    ; Load BASE
    ldi64 r11, var_base
    ldn r10, r11              ; R10 = BASE

w_tnum_loop:
    cmpi r12, 0
    lbreq w_tnum_done

    ; Read char at addr
    ld.b r0, r9               ; R0 = char

    ; char_to_digit: '0'-'9' → 0-9, 'A'-'Z' → 10-35, 'a'-'z' → 10-35
    subi r0, 0x30
    cmpi r0, 10
    brcc w_tnum_digit          ; < 10 → it's a digit 0-9
    ; Try uppercase: restore, subtract 'A', add 10
    addi r0, 0x30
    subi r0, 0x41
    cmpi r0, 26
    brcs w_tnum_try_lc         ; >= 26 → try lowercase
    addi r0, 10
    br w_tnum_check
w_tnum_try_lc:
    addi r0, 0x41
    subi r0, 0x61
    cmpi r0, 26
    lbrcs w_tnum_done          ; >= 26 → not a letter → stop
    addi r0, 10
w_tnum_check:
    ; R0 = digit value. Check digit < BASE
    cmp r0, r10
    lbreq w_tnum_done          ; digit == BASE → stop
    lbrgt w_tnum_done          ; digit > BASE → stop
w_tnum_digit:
    ; Also check digit < BASE for the 0-9 path
    cmp r0, r10
    lbreq w_tnum_done
    lbrgt w_tnum_done
    ; ud = ud * BASE + digit
    mul r1, r10
    add r1, r0
    inc r9
    dec r12
    lbr w_tnum_loop

w_tnum_done:
    ; Write back: len, addr, ud_hi, ud_lo
    str r14, r12              ; len
    mov r11, r14
    addi r11, 8
    str r11, r9               ; addr
    mov r11, r14
    addi r11, 16
    str r11, r1               ; ud_hi
    ; ud_lo = 0 (we folded everything into ud_hi)
    mov r11, r14
    addi r11, 24
    ldi r0, 0
    str r11, r0
    ret.l

; QUIT ( -- )
;   Reset return stack, enter outer interpreter loop. Does not return.
;   The data stack stays: in a background slot, the foreground's.
w_quit:
    ldi64 r11, quit_keep_stack
    call.l r11
    halt


; =====================================================================
;  Bus Fault Handler
; =====================================================================
bus_fault_handler:
    ; Checked SHA3/Keccak/WOTS accesses use two private byte helpers, the
    ; checked entropy publisher has one private RAND8 site, and the checked
    ; image words have three TACC sites: TACC-SEND's store and TACC-RELAY's
    ; load and store.  A fault saves the architectural end-of-instruction
    ; PC, so recognize only the instruction immediately following one of
    ; those accesses.  Returning with a checked status skips the faulting
    ; access exactly once and leaves every unrelated bus fault on the
    ; diagnostic path below.  No mutable recovery flag is shared between
    ; cores.
    ldn r0, r15                       ; saved end PC
    ldi64 r1, .sha3_mmio_read8_return
    cmp r0, r1
    lbreq .bus_fault_checked_sha3
    ldi64 r1, .sha3_mmio_write8_return
    cmp r0, r1
    lbreq .bus_fault_checked_sha3
    ldi64 r1, .entropy_fill_rand8_return
    cmp r0, r1
    lbreq .bus_fault_checked_entropy
    ldi64 r1, .tacc_send_store_return
    cmp r0, r1
    lbreq .bus_fault_checked_tacc
    ldi64 r1, .tacc_relay_load_return
    cmp r0, r1
    lbreq .bus_fault_checked_tacc
    ldi64 r1, .tacc_relay_store_return
    cmp r0, r1
    lbreq .bus_fault_checked_tacc

    ; ---- Phase 9: capture diagnostics into stack before any calls ----
    ; Push order: addr (top), PSEL, T (bottom).  Print order: addr, PSEL, T.
    csrr r0, 0x08               ; T register
    subi r15, 8
    str r15, r0
    csrr r0, 0x01               ; faulting PSEL
    subi r15, 8
    str r15, r0
    csrr r0, 0x25               ; fault address
    subi r15, 8
    str r15, r0
    ; Stack: [SP+0]=addr, [SP+8]=PSEL, [SP+16]=T
    ; Reset PSEL to R3 in case fault hit during SEP R4/R5/R6
    ldi r1, 3
    csrw 0x01, r1
    ; Restore the BIOS fixed-role registers the faulting code may have left
    ; mid-use, as an instruction fault does: UART base, SEP-dispatched I/O,
    ; TX ring, and the NEXT and EXIT handlers the recovery runs Forth with.
    ldi64 r8, 0xFFFF_FF00_0000_0000
    ldi64 r4, emit_char
    ldi64 r5, key_char
    ldi64 r6, print_hex_byte
    ldi64 r11, tx_ring
    mov r19, r11
    ldi64 r11, forth_next
    mov r16, r11
    ldi64 r11, forth_exit
    mov r17, r11
    ; Print: "\n*** BUS FAULT @ "
    ldi64 r10, str_busfault
    ldi64 r11, print_str
    call.l r11
    ; Pop and print fault address
    ldn r1, r15
    addi r15, 8
    ldi64 r11, print_hex32
    call.l r11
    ; Print " SEP="
    ldi64 r10, str_fault_sep
    ldi64 r11, print_str
    call.l r11
    ; Pop and print PSEL
    ldn r1, r15
    addi r15, 8
    sep r6
    ; Print " T="
    ldi64 r10, str_fault_t
    ldi64 r11, print_str
    call.l r11
    ; Pop and print T register
    ldn r1, r15
    addi r15, 8
    sep r6
    ; Print " ERR=" + CSR_BUS_ERR sticky latch (§6c diagnostic)
    ldi64 r10, str_fault_buserr
    ldi64 r11, print_str
    call.l r11
    csrr r1, 0x5A               ; CSR_BUS_ERR sticky latch
    sep r6                       ; print low byte (port bitmap)
    ldi64 r11, print_crlf
    call.l r11
    ; Recover as an instruction fault does once it has reported, with the
    ; interrupt enable the faulting code had: core 0 returns to the prompt
    ; through ABORT, which resets both stacks and the EVALUATE depth and
    ; runs the QUIT-XT! callback, with STATE back to interpreting, and a
    ; worker core ends its job.  The trap frame is at R15 again.
    mov r11, r15
    addi r11, 8
    ldn r1, r11                       ; saved flags
    lsri r1, 6
    andi r1, 1
    csrw 0x09, r1                     ; IE
    lbr fault_recover

.bus_fault_checked_sha3:
    ldi r0, 6                         ; HARDWARE/PROTOCOL
    rti

.bus_fault_checked_entropy:
    ldi r0, 1                         ; UNAVAILABLE
    rti

.bus_fault_checked_tacc:
    ldi r0, 1                         ; the access faulted; the word decides
    rti

; =====================================================================
;  Software Trap Handler (Syscall Dispatcher)
; =====================================================================
;
;  TRAP pushes flags+priv (64-bit) and PC (64-bit) onto R15.
;  R1 = syscall number (set by caller before TRAP).
;
;  Syscall 0 — SYS_EXIT: clear privilege bit in saved context so that
;  RTI returns to supervisor mode.  Used by SYS-EXIT / APP-EVAL.
;
sw_trap_handler:
    cmpi r1, 0
    breq .sw_trap_exit
    ; Unknown syscall — just return
    rti
.sw_trap_exit:
    ; Stack: [R15+0]=saved_PC, [R15+8]=saved_flags+priv
    ; Clear bit 8 (privilege) so RTI restores supervisor mode
    addi r15, 8
    ldn r1, r15
    andi r1, 0xFF
    str r15, r1
    subi r15, 8
    rti

; =====================================================================
;  Privilege Fault Handler
; =====================================================================
priv_fault_handler:
    ; ---- Phase 9: capture diagnostics into stack before any calls ----
    csrr r0, 0x08               ; T register
    subi r15, 8
    str r15, r0
    csrr r0, 0x01               ; faulting PSEL
    subi r15, 8
    str r15, r0
    csrr r0, 0x25               ; fault address
    subi r15, 8
    str r15, r0
    ; Stack: [SP+0]=addr, [SP+8]=PSEL, [SP+16]=T
    ldi r1, 3
    csrw 0x01, r1               ; PSEL ← R3 (safe)
    ; Re-initialise I/O dispatch
    ldi64 r8, 0xFFFF_FF00_0000_0000
    ldi64 r4, emit_char
    ldi64 r5, key_char
    ldi64 r6, print_hex_byte
    ; Print: "\n*** PRIVILEGE FAULT @ "
    ldi64 r10, str_privfault
    ldi64 r11, print_str
    call.l r11
    ; Pop and print fault address
    ldn r1, r15
    addi r15, 8
    ldi64 r11, print_hex32
    call.l r11
    ; Print " SEP="
    ldi64 r10, str_fault_sep
    ldi64 r11, print_str
    call.l r11
    ; Pop and print PSEL
    ldn r1, r15
    addi r15, 8
    sep r6
    ; Print " T="
    ldi64 r10, str_fault_t
    ldi64 r11, print_str
    call.l r11
    ; Pop and print T register
    ldn r1, r15
    addi r15, 8
    sep r6
    ldi64 r11, print_crlf
    call.l r11
    ; Resume REPL — skip the 16 bytes _trap() pushed
    addi r15, 16
    ldi64 r11, quit_loop
    call.l r11
    halt

; =====================================================================
;  Instruction Fault Handlers (IVT slots 2, 3, 4)
; =====================================================================
;
;  ILLEGAL OP, ALIGN FAULT, and DIV ZERO report the fault and recover
;  instead of vectoring through an empty IVT slot to address 0, which
;  silently restarted the machine.  The trap frame holds the PC after the
;  faulting instruction ([R15]) and the saved flags ([R15+8]); an
;  alignment fault also records its address in TRAP_ADDR (CSR 0x25).
;
;  A callback installed with FAULT-XT! runs first, with the fault's
;  standard throw code on the data stack: -21 (unsupported operation) for
;  an illegal instruction, -23 (address alignment exception), and -10
;  (division by zero).  KDOS installs one that THROWs the code to the
;  innermost CATCH of the faulting context and never returns.  The callback
;  runs with the BIOS fixed-role registers restored, the interrupt enable
;  the faulting code had, and the trap frame still on the return stack.
;
;  With no callback, or when it returns, the fault is reported in one line:
;  the fault, the address for an alignment fault, the PC after the faulting
;  instruction, and the core ID.  Core 0 then recovers as an undefined word
;  does, with clean stacks: interpret STATE, a closed temporary IF block,
;  the EVALUATE depth reset, and the prompt.  A worker core ends its job
;  as its aborts do (worker_quit): its own stacks, the QUIT-XT! callback,
;  a cleared slot so CORE-STATUS reports it idle, and its idle loop.
;
;  R9 carries the fault kind, an index into fault_names and fault_codes:
;  0 an illegal instruction, 1 an alignment fault, 2 a division by zero,
;  and 3 PAUSE or TASK-YIELD refused, an illegal instruction too.
;
illegal_op_handler:
    ldi r9, 0
    ; A PAUSE or TASK-YIELD refused at task_word_refused's ILLEGAL is the
    ; same fault, -21, under its own name in the report.  The trap frame's
    ; PC is the address after the faulting byte; R0 and R11 are free here,
    ; since fault_report never resumes the faulting code.
    ldn r0, r15
    ldi64 r11, task_word_refused_resume
    cmp r0, r11
    brne .illegal_op_named
    ldi r9, 3
.illegal_op_named:
    lbr fault_report
align_fault_handler:
    ldi r9, 1
    lbr fault_report
div_zero_handler:
    ldi r9, 2
    lbr fault_report

; Stack-bounds fault handler (IVT slot 11).  Reads STK_STATUS (CSR 0x2B),
; takes the return stack's cause first when both crossed, clamps R14 into
; [max(DS_FLOOR - 8, 0), DS_TOP], records the fault in the per-core boot
; arena table before invoking FAULT-XT!, and joins fault_report.
stack_fault_handler:
    ldi64 r3, .stack_fault_body
    sep r3
.stack_fault_body:
    csrr r0, 0x2B                     ; STK_STATUS
    mov r1, r0
    andi r1, 0x08                     ; RS > RS_TOP (-6)
    cmpi r1, 0
    brne .sf_kind_rs_under
    mov r1, r0
    andi r1, 0x04                     ; RS < RS_FLOOR (-5)
    cmpi r1, 0
    brne .sf_kind_rs_over
    mov r1, r0
    andi r1, 0x02                     ; DS > DS_TOP (-4)
    cmpi r1, 0
    brne .sf_kind_ds_under
    ldi r9, 4                         ; DS < DS_FLOOR (-3)
    br .sf_clamp_ds
.sf_kind_ds_under:
    ldi r9, 5
    br .sf_clamp_ds
.sf_kind_rs_over:
    ldi r9, 6
    br .sf_clamp_ds
.sf_kind_rs_under:
    ldi r9, 7
.sf_clamp_ds:
    ; Clamp R14 into [max(DS_FLOOR - 8, 0), DS_TOP]
    csrr r1, 0x28                     ; DS_TOP
    cmp r14, r1
    brle .sf_clamp_ds_lo
    mov r14, r1
.sf_clamp_ds_lo:
    csrr r1, 0x27                     ; DS_FLOOR
    cmpi r1, 8
    brcc .sf_ds_lo_zero
    subi r1, 8
    br .sf_ds_lo_chk
.sf_ds_lo_zero:
    ldi r1, 0
.sf_ds_lo_chk:
    cmp r14, r1
    brcs .sf_record
    mov r14, r1
.sf_record:
    ; Record this stack fault in the boot arena before calling FAULT-XT!
    ; Layout at var_stack_fault_base:
    ;   +0: num_full
    ;   +8 + COREID*32: {count, first_code, first_addr, first_pc}
    ldi64 r11, var_stack_fault_base
    ldn r11, r11
    cmpi r11, 0
    breq .sf_join
    csrr r0, 0x20                     ; COREID
    ldn r1, r11                       ; num_full
    cmp r0, r1
    brcs .sf_join                     ; COREID >= num_full
    lsli r0, 5                        ; COREID * 32
    addi r11, 8
    add r11, r0                       ; entry ptr
    ldn r1, r11                       ; count
    cmpi r1, 0
    brne .sf_rec_inc
    ; First stack fault on this core: record code, TRAP_ADDR, saved PC
    mov r0, r9
    lsli r0, 3
    ldi64 r7, fault_codes
    add r7, r0
    ldn r0, r7                        ; throw code
    mov r7, r11
    addi r7, 8
    str r7, r0                        ; first_code
    csrr r0, 0x25                     ; TRAP_ADDR
    addi r7, 8
    str r7, r0                        ; first_addr
    ldn r0, r15                       ; saved PC from trap frame
    addi r7, 8
    str r7, r0                        ; first_pc
.sf_rec_inc:
    inc r1
    str r11, r1                       ; count++
.sf_join:

fault_report:
    ; The fault may have hit inside a SEP routine, so move to R3 as the
    ; program counter the way secondary_core_entry does.  With PSEL = 3
    ; already, the LDI64 itself continues at the body.
    ldi64 r3, .fault_body
    sep r3
.fault_body:
    ; Restore the BIOS fixed-role registers the faulting code may have
    ; left mid-use: UART base, SEP-dispatched I/O, TX ring, JIT dispatch.
    ldi64 r8, 0xFFFF_FF00_0000_0000
    ldi64 r4, emit_char
    ldi64 r5, key_char
    ldi64 r6, print_hex_byte
    ldi64 r11, tx_ring
    mov r19, r11
    ldi64 r11, forth_next
    mov r16, r11
    ldi64 r11, forth_exit
    mov r17, r11
    ; The trap masked interrupts; restore the enable the faulting code had.
    mov r11, r15
    addi r11, 8
    ldn r1, r11                       ; saved flags
    lsri r1, 6
    andi r1, 1
    csrw 0x09, r1                     ; IE
    ; R9, R12, and R13 survive print_str, print_hex32, and SEP R6.
    csrr r0, 0x25                     ; TRAP_ADDR
    mov r13, r0

    ldi64 r11, var_fault_xt
    ldn r11, r11
    cmpi r11, 0
    breq .fault_print
    subi r15, 8
    str r15, r9                       ; the kind and TRAP_ADDR outlive
    subi r15, 8
    str r15, r13                      ;   a callback that returns
    mov r0, r9
    ldi r1, 3
    shl r0, r1
    ldi64 r7, fault_codes
    add r7, r0
    ldn r1, r7
    subi r14, 8
    str r14, r1                       ; ( throw-code )
    call.l r11
    ldn r13, r15
    addi r15, 8
    ldn r9, r15
    addi r15, 8

.fault_print:
    ldn r12, r15                      ; PC after the faulting instruction
    mov r0, r9
    ldi r1, 3
    shl r0, r1
    ldi64 r7, fault_names
    add r7, r0
    ldn r10, r7
    ldi64 r11, print_str
    call.l r11                        ; the fault name
    cmpi r9, 1                        ; alignment (1) and stack faults (4..7) name TRAP_ADDR
    breq .fault_print_addr
    cmpi r9, 4
    brcc .fault_pc
.fault_print_addr:
    mov r1, r13
    ldi64 r11, print_fault_hex64
    call.l r11
.fault_pc:
    ldi64 r10, str_fault_pc
    ldi64 r11, print_str
    call.l r11
    mov r1, r12
    ldi64 r11, print_fault_hex64
    call.l r11
    ldi64 r10, str_fault_core
    ldi64 r11, print_str
    call.l r11
    csrr r1, 0x20                     ; COREID
    sep r6
    ldi64 r11, print_crlf
    call.l r11

; A reported fault recovers here, the bus-fault handler's included.
fault_recover:
    csrr r0, 0x20
    cmpi r0, 0
    lbrne worker_quit                 ; a worker ends its job

    ; ---- Core 0: back to the prompt ----
    ldi r1, 0
    ldi64 r11, var_state
    str r11, r1                       ; interpret
    ldi64 r11, var_compile_active
    str r11, r1
    ldi64 r11, var_def_entry
    str r11, r1                       ; an unfinished definition stays unpublished
    ldi64 r11, w_abort                ; stacks, EVALUATE depth, QUIT
    mov r3, r11

; A worker's job ends here when it faults, aborts or quits: ABORT, ABORT"
; and QUIT on a worker come here in place of core 0's prompt, and the
; interpreter state they reset on core 0 stays core 0's.  The worker takes
; its own stacks again, and the callback installed with QUIT-XT! runs on
; them, as forth_quit runs it on core 0: KDOS clears this core's exception
; chain, whose frames died with the abandoned return stack.  The worker
; then clears its slot, so CORE-STATUS reports it idle, enables interrupts
; and returns to its idle loop.
worker_quit:
    mov r15, r2                       ; RSP = zone top
    mov r11, r2
    ldi64 r12, 0x8000
    sub r11, r12
    mov r14, r11                      ; DSP = zone top - 0x8000 (via scratch)
    ldi64 r11, var_quit_xt
    ldn r11, r11
    cmpi r11, 0
    breq .worker_quit_slot
    call.l r11
.worker_quit_slot:
    csrr r0, 0x20
    lsli r0, 3                        ; core_id * 8
    ldi64 r11, worker_xt_table
    add r11, r0
    ldi r1, 0
    str r11, r1                       ; worker_xt[core_id] = 0
    ei
    lbr secondary_idle_loop

fault_names:
    .dq str_fault_illegal
    .dq str_fault_align
    .dq str_fault_divzero
    .dq str_fault_task_refused
    .dq str_fault_ds_overflow
    .dq str_fault_ds_underflow
    .dq str_fault_rs_overflow
    .dq str_fault_rs_underflow
fault_codes:
    .dq 0xFFFFFFFFFFFFFFEB            ; -21 unsupported operation
    .dq 0xFFFFFFFFFFFFFFE9            ; -23 address alignment exception
    .dq 0xFFFFFFFFFFFFFFF6            ; -10 division by zero
    .dq 0xFFFFFFFFFFFFFFEB            ; -21: PAUSE or TASK-YIELD refused
    .dq 0xFFFFFFFFFFFFFFFD            ; -3 data stack overflow
    .dq 0xFFFFFFFFFFFFFFFC            ; -4 data stack underflow
    .dq 0xFFFFFFFFFFFFFFFB            ; -5 return stack overflow
    .dq 0xFFFFFFFFFFFFFFFA            ; -6 return stack underflow

; STACK-FLOOR! ( addr -- )  set core 0 foreground DS_FLOOR (record + live CSR)
w_stack_floor_store:
    ldn r1, r14
    addi r14, 8
    ldi64 r11, var_fg_ds_floor
    str r11, r1
    csrr r0, 0x20
    cmpi r0, 0
    brne .sfs_done
    ldi64 r11, var_task_active
    ldn r0, r11
    cmpi r0, 0
    brne .sfs_done
    csrw 0x27, r1
.sfs_done:
    ret.l

; STACK-BOUNDS@ ( -- ds-floor ds-top rs-floor rs-top )
w_stack_bounds_fetch:
    csrr r0, 0x27
    subi r14, 8
    str r14, r0
    csrr r0, 0x28
    subi r14, 8
    str r14, r0
    csrr r0, 0x29
    subi r14, 8
    str r14, r0
    csrr r0, 0x2A
    subi r14, 8
    str r14, r0
    ret.l

; STACK-FAULT-BASE ( -- addr )  boot-arena per-full-core stack-fault record table
w_stack_fault_base:
    ldi64 r11, var_stack_fault_base
    ldn r1, r11
    subi r14, 8
    str r14, r1
    ret.l

; print_fault_hex64: R1 -> 16 hex chars.  Clobbers R0, R1, R7, and R11;
;   the value waits on the return stack while the high half prints.
print_fault_hex64:
    subi r15, 8
    str r15, r1                       ; keep the value
    lsri r1, 8
    lsri r1, 8
    lsri r1, 8
    lsri r1, 8                        ; high 32 bits
    ldi64 r11, print_hex32
    call.l r11
    ldn r1, r15
    addi r15, 8
    ldi64 r11, print_hex32
    call.l r11
    ret.l

; =====================================================================
;  User-Mode Transition Words
; =====================================================================

; ENTER-USER — no-op (hardware user mode removed)
w_enter_user:
    ret.l

; SYS-EXIT — no-op (hardware user mode removed)
w_sys_exit:
    ret.l

; PRIV@ — push current privilege level (0=supervisor, 1=user)
w_priv_fetch:
    csrr r0, 0x0A
    subi r14, 8
    str r14, r0
    ret.l

; MPU-BASE! ( n -- ) — set MPU lower bound (CSR 0x0B)
w_mpu_base_store:
    ldn r0, r14
    addi r14, 8
    csrw 0x0B, r0
    ret.l

; MPU-LIMIT! ( n -- ) — set MPU upper bound (CSR 0x0C)
w_mpu_limit_store:
    ldn r0, r14
    addi r14, 8
    csrw 0x0C, r0
    ret.l

; MPU-BASE@ ( -- n ) — read MPU lower bound
w_mpu_base_fetch:
    csrr r0, 0x0B
    subi r14, 8
    str r14, r0
    ret.l

; MPU-LIMIT@ ( -- n ) — read MPU upper bound
w_mpu_limit_fetch:
    csrr r0, 0x0C
    subi r14, 8
    str r14, r0
    ret.l

; CL-PRIV! ( n -- ) — set cluster privilege level (CSR 0x6D)
w_cl_priv_store:
    ldn r0, r14
    addi r14, 8
    csrw 0x6D, r0
    ret.l

; CL-PRIV@ ( -- n ) — read cluster privilege level
w_cl_priv_fetch:
    csrr r0, 0x6D
    subi r14, 8
    str r14, r0
    ret.l

; CL-MPU-BASE! ( n -- ) — set cluster MPU lower bound (CSR 0x6E)
w_cl_mpu_base_store:
    ldn r0, r14
    addi r14, 8
    csrw 0x6E, r0
    ret.l

; CL-MPU-LIMIT! ( n -- ) — set cluster MPU upper bound (CSR 0x6F)
w_cl_mpu_limit_store:
    ldn r0, r14
    addi r14, 8
    csrw 0x6F, r0
    ret.l

; CL-MPU-BASE@ ( -- n ) — read cluster MPU lower bound
w_cl_mpu_base_fetch:
    csrr r0, 0x6E
    subi r14, 8
    str r14, r0
    ret.l

; CL-MPU-LIMIT@ ( -- n ) — read cluster MPU upper bound
w_cl_mpu_limit_fetch:
    csrr r0, 0x6F
    subi r14, 8
    str r14, r0
    ret.l

; =====================================================================
;  SEP Diagnostic Words  (Phase 9)
; =====================================================================

; SEP-PSEL@ ( -- n )  push current PSEL (which register is PC)
w_sep_psel_fetch:
    csrr r0, 0x01
    subi r14, 8
    str r14, r0
    ret.l

; SEP-XSEL@ ( -- n )  push current XSEL (which register is X)
w_sep_xsel_fetch:
    csrr r0, 0x02
    subi r14, 8
    str r14, r0
    ret.l

; SEP-T@ ( -- n )  push T register (last MARK snapshot: XSEL||PSEL)
w_sep_t_fetch:
    csrr r0, 0x08
    subi r14, 8
    str r14, r0
    ret.l

; SEP-SNAP ( -- )  snapshot XSEL||PSEL into T register (safe, no push)
;   Unlike raw MARK, this does not push T or modify XSEL.
w_sep_snap:
    csrr r0, 0x02               ; XSEL
    lsli r0, 4
    csrr r1, 0x01               ; PSEL
    or r0, r1
    csrw 0x08, r0               ; T ← XSEL||PSEL
    ret.l

; =====================================================================
;  Framebuffer — MMIO at 0xFFFF_FF00_0000_0A00
; =====================================================================
;  A memory-mapped framebuffer controller.  Does not own pixel memory;
;  scanout resolves the VRAM, XMEM, or HBW address set by FB-BASE!.
;  Register offsets (from 0x0A00):
;    0x00  FB_BASE     (RW)  64-bit pixel data address
;    0x08  FB_WIDTH    (RW)  32-bit width in pixels
;    0x10  FB_HEIGHT   (RW)  32-bit height in pixels
;    0x18  FB_STRIDE   (RW)  32-bit bytes per scanline
;    0x20  FB_MODE     (RW)   8-bit pixel format
;    0x28  FB_ENABLE   (RW)   8-bit enable flags
;    0x30  FB_VSYNC    (RW)  32-bit frame counter / ack
;    0x38  FB_PAL_IDX  (W)    8-bit palette index
;    0x40  FB_PAL_DATA (W)   32-bit palette RGB entry
;    0x48  FB_STATUS   (R)    8-bit status

; FB-BASE! ( addr -- )  Set framebuffer base address (64-bit LE write).
w_fb_base_store:
    ldn r9, r14              ; pop addr
    addi r14, 8
    ldi64 r7, 0xFFFF_FF00_0000_0A00    ; FB_BASE offset 0x00
    ldi r12, 0
.fb_base_loop:
    mov r11, r7
    add r11, r12
    st.b r11, r9
    ldi r0, 8
    shr r9, r0
    addi r12, 1
    cmpi r12, 8
    brcc .fb_base_loop
    ret.l

; FB-WIDTH! ( n -- )  Set framebuffer width (32-bit LE write).
w_fb_width_store:
    ldn r9, r14
    addi r14, 8
    ldi64 r7, 0xFFFF_FF00_0000_0A08    ; FB_WIDTH offset 0x08
    ldi r12, 0
.fb_width_loop:
    mov r11, r7
    add r11, r12
    st.b r11, r9
    ldi r0, 8
    shr r9, r0
    addi r12, 1
    cmpi r12, 4
    brcc .fb_width_loop
    ret.l

; FB-HEIGHT! ( n -- )  Set framebuffer height (32-bit LE write).
w_fb_height_store:
    ldn r9, r14
    addi r14, 8
    ldi64 r7, 0xFFFF_FF00_0000_0A10    ; FB_HEIGHT offset 0x10
    ldi r12, 0
.fb_height_loop:
    mov r11, r7
    add r11, r12
    st.b r11, r9
    ldi r0, 8
    shr r9, r0
    addi r12, 1
    cmpi r12, 4
    brcc .fb_height_loop
    ret.l

; FB-STRIDE! ( n -- )  Set framebuffer stride in bytes (32-bit LE write).
w_fb_stride_store:
    ldn r9, r14
    addi r14, 8
    ldi64 r7, 0xFFFF_FF00_0000_0A18    ; FB_STRIDE offset 0x18
    ldi r12, 0
.fb_stride_loop:
    mov r11, r7
    add r11, r12
    st.b r11, r9
    ldi r0, 8
    shr r9, r0
    addi r12, 1
    cmpi r12, 4
    brcc .fb_stride_loop
    ret.l

; FB-MODE! ( n -- )  Set pixel mode (byte write).
w_fb_mode_store:
    ldn r0, r14
    addi r14, 8
    ldi64 r7, 0xFFFF_FF00_0000_0A20    ; FB_MODE offset 0x20
    st.b r7, r0
    ret.l

; FB-MODE@ ( -- n )  Read pixel mode.
w_fb_mode_fetch:
    ldi64 r7, 0xFFFF_FF00_0000_0A20
    ld.b r0, r7
    subi r14, 8
    str r14, r0
    ret.l

; FB-ENABLE ( -- )  Enable framebuffer scanout (set bit 0 of ENABLE).
w_fb_enable:
    ldi64 r7, 0xFFFF_FF00_0000_0A28    ; FB_ENABLE offset 0x28
    ld.b r0, r7
    ori r0, 1
    st.b r7, r0
    ret.l

; FB-DISABLE ( -- )  Disable framebuffer scanout.
w_fb_disable:
    ldi64 r7, 0xFFFF_FF00_0000_0A28
    ldi r0, 0
    st.b r7, r0
    ret.l

; FB-VSYNC@ ( -- n )  Read vsync frame counter (32-bit LE).
w_fb_vsync_fetch:
    ldi64 r7, 0xFFFF_FF00_0000_0A30    ; FB_VSYNC offset 0x30
    ldi r0, 0
    ldi r12, 0
.fb_vsync_rd_loop:
    mov r11, r7
    add r11, r12
    ld.b r9, r11
    mov r1, r12
    ldi r13, 3
    shl r1, r13              ; r1 = byte_idx * 8
    shl r9, r1
    or r0, r9
    addi r12, 1
    cmpi r12, 4
    brcc .fb_vsync_rd_loop
    subi r14, 8
    str r14, r0
    ret.l

; FB-VSYNC-ACK ( -- )  Acknowledge vsync interrupt (write 1 to VSYNC).
w_fb_vsync_ack:
    ldi64 r7, 0xFFFF_FF00_0000_0A30
    ldi r0, 1
    st.b r7, r0
    ldi r0, 0
    addi r7, 1
    st.b r7, r0
    addi r7, 1
    st.b r7, r0
    addi r7, 1
    st.b r7, r0
    ret.l

; FB-PAL! ( rgb index -- )  Set palette entry. rgb = 0x00RRGGBB.
w_fb_pal_store:
    ldn r9, r14              ; pop index
    addi r14, 8
    ldn r1, r14              ; pop rgb
    addi r14, 8
    ; Write index to FB_PAL_IDX
    ldi64 r7, 0xFFFF_FF00_0000_0A38    ; FB_PAL_IDX offset 0x38
    st.b r7, r9
    ; Write 32-bit RGB to FB_PAL_DATA (4 bytes LE)
    ldi64 r7, 0xFFFF_FF00_0000_0A40    ; FB_PAL_DATA offset 0x40
    ldi r12, 0
.fb_pal_loop:
    mov r11, r7
    add r11, r12
    st.b r11, r1
    ldi r0, 8
    shr r1, r0
    addi r12, 1
    cmpi r12, 4
    brcc .fb_pal_loop
    ret.l

; FB-STATUS@ ( -- n )  Read framebuffer status register.
w_fb_status_fetch:
    ldi64 r7, 0xFFFF_FF00_0000_0A48    ; FB_STATUS offset 0x48
    ld.b r0, r7
    subi r14, 8
    str r14, r0
    ret.l

; FB-SETUP ( width height mode -- )  Configure framebuffer in one call.
;   Sets base to dedicated VRAM (0xFF00_0000), sets width/height/stride/mode,
;   does NOT enable — caller must use FB-ENABLE separately.
;   Uses ONLY scratch regs: R0, R1, R7, R9, R11, R12, R13.
;   Sub-words clobber R0, R7, R9, R11, R12.  R1 and R13 survive calls.
;   Plan: r1 = width (preserved), r13 = mode (preserved),
;         height stashed on DSP below working area.
w_fb_setup:
    ; Pop args: ( width height mode -- )  TOS = mode
    ldn r13, r14             ; r13 = mode   (survives sub-calls)
    addi r14, 8
    ldn r9, r14              ; r9  = height (temp — stash to DSP)
    addi r14, 8
    ldn r1, r14              ; r1  = width  (survives sub-calls)
    addi r14, 8
    ; Stash height on data stack
    subi r14, 8
    str r14, r9              ; [DSP+0] = height
    ; 1) FB_BASE = 0xFF00_0000  (dedicated VRAM)
    ldi64 r9, 0xFF000000
    subi r14, 8
    str r14, r9              ; push base for w_fb_base_store
    ldi64 r11, w_fb_base_store
    call.l r11               ; pops base; DSP → stashed height
    ; 2) FB-WIDTH!  — width is in r1
    subi r14, 8
    str r14, r1              ; push width
    ldi64 r11, w_fb_width_store
    call.l r11               ; pops width; DSP → stashed height
    ; 3) FB-HEIGHT!  — height is TOS (stashed earlier)
    ;    Already on top of stack — just call
    ldi64 r11, w_fb_height_store
    call.l r11               ; pops height
    ; 4) Compute stride = width * bytes_per_pixel
    ;    mode 0 → 1 (<<0), mode 1/2 → 2 (<<1), mode 3 → 4 (<<2)
    mov r9, r1               ; r9 = width (r1 still intact)
    cmpi r13, 3
    brcc .fb_setup_not4
    ldi r0, 2
    shl r9, r0               ; width * 4
    br .fb_setup_stride
.fb_setup_not4:
    cmpi r13, 1
    brcc .fb_setup_not2
    ldi r0, 1
    shl r9, r0               ; width * 2
    br .fb_setup_stride
.fb_setup_not2:
.fb_setup_stride:
    subi r14, 8
    str r14, r9              ; push stride
    ldi64 r11, w_fb_stride_store
    call.l r11               ; pops stride
    ; 5) FB-MODE!
    subi r14, 8
    str r14, r13             ; push mode
    ldi64 r11, w_fb_mode_store
    call.l r11               ; pops mode
    ret.l

; =====================================================================
;  Cooperative Multitasking  [Phase 8]
; =====================================================================
;
; 4-task round-robin cooperative multitasking using SEP R20.
;
; Task 0 (R3) is the REPL — always active.  Tasks 1–3 are background
; slots.  All tasks run with PSEL=3 (so the NEXT handler R16 can read
; inline XTs from R3).  R20 is the yield handler register: background
; tasks do SEP R20 to yield, which freezes R3 (task continuation) and
; jumps to the yield handler in PAUSE.
;
; PAUSE dispatches a task by overwriting R3 (the active PC) with the
; task's saved continuation: "mov r3, r1" is an unconditional jump
; that keeps PSEL=3.  The yield handler (pause_yield_handler) saves
; the frozen R3 as the task's continuation and restores Task 0.
;
; R20 is a REX-extended register (R16-R31) chosen specifically to avoid
; conflicts with R13 and other low registers used as scratch throughout
; the BIOS.
;
; Each task has independent DSP/RSP stored in var_task_dsps[]/var_task_rsps[].
; Task 0's DSP is pushed onto its own RSP before switching;
; var_task0_rsp holds Task 0's RSP during the switch.
;
; Round-robin scan: PAUSE checks slots 1, 2, 3 in order starting from
; the slot after the last-run task.  At most 3 iterations (bounded).
; Cost: ~2 cycles per inactive slot skipped.
;
; Unlike the IPI-based CORE-DISPATCH (preemptive, cross-core), this is
; cooperative, same-core — complementary mechanisms.

; PAUSE ( -- )  yield to next active background task (no-op if none active)
;   PAUSE belongs to core 0's foreground.  In a running slot it would save
;   the slot's stacks as the foreground's, and a worker core has no slots of
;   its own, so there it would run one of core 0's and race core 0 for the
;   slot's records.  Both take the illegal-operation fault instead
;   (task_word_refused).
w_pause:
    csrr r0, 0x20
    cmpi r0, 0
    lbrne task_word_refused     ; a worker core
    ldi64 r11, var_task_active
    ldn r0, r11
    cmpi r0, 0
    lbrne task_word_refused     ; a running slot
    ; ---- Find next active task (round-robin scan) ----
    ldi64 r11, var_task_index
    ldn r7, r11                 ; r7 = last-run task index
    ldi r12, 3                  ; r12 = attempts remaining
.pause_scan:
    addi r7, 1
    cmpi r7, 4
    brne .pause_idx_ok
    ldi r7, 1                  ; wrap: 4 → 1
.pause_idx_ok:
    ; Load var_task_pcs[r7] — base + r7*8
    ldi64 r11, var_task_pcs
    mov r1, r7
    lsli r1, 3
    add r11, r1
    ldn r1, r11                 ; r1 = task_pcs[r7]
    cmpi r1, 0
    brne .pause_found           ; found an active task
    subi r12, 1
    cmpi r12, 0
    brgt .pause_scan            ; try next slot
    ; No active tasks — return as NOP
    ret.l

.pause_found:
    ; ---- Record which task we're switching to ----
    ldi64 r11, var_task_index
    str r11, r7                 ; save current task index

    ; ---- Save Task 0 DSP on its own return stack ----
    subi r15, 8
    str r15, r14
    ; ---- Save Task 0 RSP to memory ----
    ldi64 r11, var_task0_rsp
    str r11, r15

    ; ---- Install target slot's stack bounds before moving R14 and R15 ----
    mov r1, r7
    subi r1, 1
    lsli r1, 3
    ldi64 r11, task_slot_dstack_floors
    add r11, r1
    ldn r0, r11
    csrw 0x27, r0
    ldi64 r11, task_slot_dstack_tops
    add r11, r1
    ldn r0, r11
    csrw 0x28, r0
    ldi64 r11, task_slot_rstack_floors
    add r11, r1
    ldn r0, r11
    csrw 0x29, r0
    ldi64 r11, task_slot_rstack_tops
    add r11, r1
    ldn r0, r11
    csrw 0x2A, r0

    ; ---- Load target task context ----
    ; DSP: var_task_dsps[r7]
    ldi64 r11, var_task_dsps
    mov r1, r7
    lsli r1, 3
    add r11, r1
    ldn r14, r11
    ; RSP: var_task_rsps[r7]
    ldi64 r11, var_task_rsps
    mov r1, r7
    lsli r1, 3
    add r11, r1
    ldn r15, r11

    ; ---- Phase 3: Dispatch via R3 so NEXT handler (R16) works ----
    ; Set R20 = yield handler (task yields back via sep r20)
    ldi64 r11, pause_yield_handler
    mov r20, r11
    ; Re-load task PC into R1
    ldi64 r11, var_task_pcs
    mov r1, r7
    lsli r1, 3
    add r11, r1
    ldn r1, r11                 ; R1 = task's saved continuation
    ; var_task_index is the round-robin cursor and deliberately remains at
    ; the last-run slot after Task 0 resumes.  Publish the actually executing
    ; coroutine separately, immediately before transferring control.
    ldi64 r11, var_task_active
    str r11, r7                 ; Task r7 is active until it yields
    ; Jump: overwrite R3 (the active PC, PSEL=3).
    ; Next instruction fetched is from the task's code.
    mov r3, r1
    ; (unreachable — execution transferred to task)

; ---- Yield handler: task did "sep r20", R3 frozen = task continuation ----
pause_yield_handler:
    ; Reload task index
    ldi64 r11, var_task_index
    ldn r7, r11

    ; Check if cleanup already zeroed the task's PC
    ldi64 r11, var_task_pcs
    mov r1, r7
    lsli r1, 3
    add r11, r1
    ldn r1, r11
    cmpi r1, 0
    breq .pause_task_done
    ; Task is still active — save its full context
    ; PC: R3 = frozen continuation (task ran with PSEL=3)
    str r11, r3                 ; var_task_pcs[r7] = R3
    ; DSP
    ldi64 r11, var_task_dsps
    mov r1, r7
    lsli r1, 3
    add r11, r1
    str r11, r14                ; var_task_dsps[r7] = R14
    ; RSP
    ldi64 r11, var_task_rsps
    mov r1, r7
    lsli r1, 3
    add r11, r1
    str r11, r15                ; var_task_rsps[r7] = R15
.pause_task_done:

    ; ---- Install foreground stack bounds before restoring Task 0 pointers ----
    ldi64 r11, var_fg_ds_floor
    ldn r0, r11
    csrw 0x27, r0
    ldi64 r11, var_fg_ds_top
    ldn r0, r11
    csrw 0x28, r0
    ldi64 r11, var_fg_rs_floor
    ldn r0, r11
    csrw 0x29, r0
    ldi64 r11, var_fg_rs_top
    ldn r0, r11
    csrw 0x2A, r0

    ; ---- Restore Task 0 ----
    ldi64 r11, var_task0_rsp
    ldn r15, r11
    ldn r14, r15              ; pop saved DSP
    addi r15, 8
    ldi64 r11, var_task_active
    ldi r1, 0
    str r11, r1                 ; foreground context is restored
    ; Pop Task 0's return address into R3 and resume (PSEL ← 3)
    ldn r3, r15
    addi r15, 8
    sep r3                    ; PSEL←3, R20 freezes, Task 0 resumes
    lbr pause_yield_handler   ; re-entry trampoline

; TASK-YIELD ( -- )  yield from any background task back to Task 0
;   Called by Tasks 1–3 via call.l (dictionary dispatch).  The SEP R20
;   freezes R3 at the ret.l; next PAUSE resumes there (via mov r3),
;   ret.l returns to the caller inside the background task.
;   Only a running slot yields.  In core 0's foreground no PAUSE is running
;   to return to, and a worker core has no slots, so both take the
;   illegal-operation fault (task_word_refused).
w_task_yield:
    csrr r0, 0x20
    cmpi r0, 0
    lbrne task_word_refused     ; a worker core
    ldi64 r11, var_task_active
    ldn r0, r11
    cmpi r0, 0
    lbreq task_word_refused     ; core 0's foreground
    sep  r20                    ; yield to PAUSE handler (R3 freezes at ret.l)
    ret.l                       ; resumes here on next PAUSE; returns to caller

; task_word_refused: PAUSE or TASK-YIELD where it cannot run.  ILLEGAL is
;   FF, which the ISA reserves as permanently illegal (docs/isa-reference.md),
;   so the refusal is the machine's own illegal-operation fault: the
;   FAULT-XT! callback receives -21, which KDOS throws to the innermost
;   CATCH, and with none the fault is reported and core 0 returns to its
;   prompt or a worker ends its job (fault_report).  illegal_op_handler
;   knows this byte by the address after it and names the refusal in the
;   report.  An installed handler that returns past the byte resumes at the
;   ret.l, so the word does nothing.
task_word_refused:
    illegal
task_word_refused_resume:
    ret.l

; task_setup_slot: shared helper — set up a background task in slot r7
;   Entry: r1 = xt, r7 = slot index (1–3)
;   Uses: r0, r1, r7, r11, r12
task_setup_slot:
    ; Store PC: var_task_pcs[r7] = xt
    ldi64 r11, var_task_pcs
    mov r0, r7
    lsli r0, 3
    add r11, r0
    str r11, r1

    ; Look up dstack_top and rstack_top from table
    ldi64 r11, task_slot_dstack_tops
    mov r0, r7
    subi r0, 1                  ; slots 1–3 → index 0–2
    lsli r0, 3
    add r11, r0
    ldn r12, r11                ; r12 = dstack_top for this slot

    ; Store DSP: var_task_dsps[r7] = dstack_top
    ldi64 r11, var_task_dsps
    mov r0, r7
    lsli r0, 3
    add r11, r0
    str r11, r12

    ; Look up rstack_top
    ldi64 r11, task_slot_rstack_tops
    mov r0, r7
    subi r0, 1
    lsli r0, 3
    add r11, r0
    ldn r12, r11                ; r12 = rstack_top for this slot

    ; Push cleanup sentinel onto task's RSP
    subi r12, 8
    ldi64 r0, task_cleanup
    str r12, r0

    ; Store RSP: var_task_rsps[r7] = rstack_top - 8
    ldi64 r11, var_task_rsps
    mov r0, r7
    lsli r0, 3
    add r11, r0
    str r11, r12
    ret.l

; Stack floor and top address tables for slots 1–3
task_slot_dstack_floors:
    .dq task1_dstack_floor
    .dq task2_dstack_floor
    .dq task3_dstack_floor
task_slot_dstack_tops:
    .dq task1_dstack_top
    .dq task2_dstack_top
    .dq task3_dstack_top
task_slot_rstack_floors:
    .dq task1_rstack_floor
    .dq task2_rstack_floor
    .dq task3_rstack_floor
task_slot_rstack_tops:
    .dq task1_rstack_top
    .dq task2_rstack_top
    .dq task3_rstack_top

; BACKGROUND ( xt -- )  start xt as Task 1 (slot 1)
w_background:
    ldn r1, r14               ; xt
    addi r14, 8
    ldi r7, 1
    ldi64 r11, task_setup_slot
    call.l r11
    ret.l

; BACKGROUND2 ( xt -- )  start xt as Task 2 (slot 2)
w_background2:
    ldn r1, r14
    addi r14, 8
    ldi r7, 2
    ldi64 r11, task_setup_slot
    call.l r11
    ret.l

; BACKGROUND3 ( xt -- )  start xt as Task 3 (slot 3)
w_background3:
    ldn r1, r14
    addi r14, 8
    ldi r7, 3
    ldi64 r11, task_setup_slot
    call.l r11
    ret.l

; task_cleanup: sentinel — runs when a background task's word returns
;   Clears var_task_pcs[current_task] and yields back to Task 0.
task_cleanup:
    ; Load current task index
    ldi64 r11, var_task_index
    ldn r7, r11
    ; Zero var_task_pcs[r7]
    ldi64 r11, var_task_pcs
    mov r1, r7
    lsli r1, 3
    add r11, r1
    ldi r1, 0
    str r11, r1
    sep  r20                    ; final yield back to PAUSE handler
    br   task_cleanup           ; unreachable but safe re-entry

; TASK-STOP ( n -- )  cancel background task in slot n (1–3)
;   Any other number names no slot and is refused before the word takes it
;   (task_slot_refused).
w_task_stop:
    ldn r7, r14               ; n = slot index
    mov r0, r7
    subi r0, 1
    cmpi r0, 3
    lbrcs task_slot_refused   ; n - 1 >= 3 unsigned: n is not 1, 2 or 3
    addi r14, 8
    ; Zero var_task_pcs[r7]
    ldi64 r11, var_task_pcs
    mov r1, r7
    lsli r1, 3
    add r11, r1
    ldi r1, 0
    str r11, r1
    ret.l

; TASK? ( n -- flag )  is background task n active? (1–3; 0, the
;   foreground, answers 0).  Any other number names no slot and is refused
;   before the word takes it (task_slot_refused).
w_task_status:
    ldn r7, r14               ; n = slot index
    cmpi r7, 4
    lbrcs task_slot_refused   ; n >= 4 unsigned, every negative n included
    addi r14, 8
    ; Load var_task_pcs[r7]
    ldi64 r11, var_task_pcs
    mov r1, r7
    lsli r1, 3
    add r11, r1
    ldn r1, r11
    cmpi r1, 0
    breq .ts_zero
    ldi r1, 1
.ts_zero:
    subi r14, 8
    str r14, r1
    ret.l

; task_slot_refused: TASK-STOP or TASK? given a number that names no slot.
;   The number stays on the stack.  The word says so as the interpreter's
;   other diagnostics do and ends the line through QUIT, keeping the data
;   stack, as the simulator's word fails without consuming the number.
task_slot_refused:
    ldi64 r10, str_no_task_slot
    ldi64 r11, print_str
    call.l r11
    ldi64 r11, quit_keep_stack
    call.l r11                ; ends the line; never returns

; TASK-ID ( -- n )  current cooperative task slot (0 = foreground/worker)
;
; This reports the executing context, unlike var_task_index, which is the
; persistent round-robin cursor.  Cooperative task dispatch exists on core 0,
; so secondary full cores report 0 and use COREID for physical-core identity.
w_task_id:
    ldi r1, 0
    csrr r0, 0x20
    cmpi r0, 0
    brne .task_id_push
    ldi64 r11, var_task_active
    ldn r1, r11
.task_id_push:
    subi r14, 8
    str r14, r1
    ret.l

; #TASKS ( -- n )  count of active background tasks
w_task_count:
    ldi r7, 0                  ; counter
    ldi r12, 1                 ; slot index
.tc_loop:
    ldi64 r11, var_task_pcs
    mov r1, r12
    lsli r1, 3
    add r11, r1
    ldn r1, r11
    cmpi r1, 0
    breq .tc_skip
    addi r7, 1
.tc_skip:
    addi r12, 1
    cmpi r12, 4
    brne .tc_loop
    subi r14, 8
    str r14, r7
    ret.l

; =====================================================================
;  UART Geometry — Terminal Dimensions
; =====================================================================
;  MMIO registers at UART_GEOM_BASE = 0xFFFF_FF00_0000_0010:
;    +0x00  COLS    (RW) 16-bit LE terminal columns
;    +0x02  ROWS    (RW) 16-bit LE terminal rows
;    +0x04  STATUS  (RW) bit 0: RESIZED (W1C), bit 1: REQ_DENIED (W1C)
;    +0x05  CTRL    (RW) bit 0: RESIZE_IE, bit 1: REQ_RESIZE
;    +0x06  REQ_COLS (RW) 16-bit LE requested columns
;    +0x08  REQ_ROWS (RW) 16-bit LE requested rows

; COLS ( -- n )  read terminal column count from UART geometry
w_cols:
    ldi64 r11, 0xFFFF_FF00_0000_0010    ; UART_GEOM_BASE + 0x00 = COLS_LO
    ld.b r0, r11
    inc r11
    ld.b r1, r11                         ; COLS_HI
    lsli r1, 8
    or  r0, r1
    subi r14, 8
    str r14, r0
    ret.l

; ROWS ( -- n )  read terminal row count from UART geometry
w_rows:
    ldi64 r11, 0xFFFF_FF00_0000_0012    ; UART_GEOM_BASE + 0x02 = ROWS_LO
    ld.b r0, r11
    inc r11
    ld.b r1, r11                         ; ROWS_HI
    lsli r1, 8
    or  r0, r1
    subi r14, 8
    str r14, r0
    ret.l

; TERMSIZE ( -- cols rows )  push both terminal dimensions
w_termsize:
    ; Read COLS
    ldi64 r11, 0xFFFF_FF00_0000_0010
    ld.b r0, r11
    inc r11
    ld.b r1, r11
    lsli r1, 8
    or  r0, r1
    subi r14, 8
    str r14, r0
    ; Read ROWS
    ldi64 r11, 0xFFFF_FF00_0000_0012
    ld.b r0, r11
    inc r11
    ld.b r1, r11
    lsli r1, 8
    or  r0, r1
    subi r14, 8
    str r14, r0
    ret.l

; RESIZED? ( -- flag )  check & clear RESIZED status flag
;   Returns TRUE (-1) if terminal was resized since last check.
w_resized_q:
    ldi64 r11, 0xFFFF_FF00_0000_0014    ; UART_GEOM_BASE + 0x04 = STATUS
    ld.b r0, r11
    andi r0, 0x01                        ; isolate RESIZED bit
    cmpi r0, 0
    breq .resq_no
    ; Clear RESIZED by writing 1 to bit 0 (W1C)
    ldi r1, 0x01
    st.b r11, r1
    ldi64 r0, 0xFFFFFFFFFFFFFFFF         ; TRUE, every bit set
    subi r14, 8
    str r14, r0
    ret.l
.resq_no:
    ldi r0, 0                            ; FALSE
    subi r14, 8
    str r14, r0
    ret.l

; RESIZE-DENIED? ( -- flag )  check & clear REQ_DENIED status flag
;   Returns TRUE (-1) if last resize request was denied.
w_resize_denied_q:
    ldi64 r11, 0xFFFF_FF00_0000_0014    ; STATUS
    ld.b r0, r11
    andi r0, 0x02                        ; isolate REQ_DENIED bit
    cmpi r0, 0
    breq .resdnq_no
    ; Clear REQ_DENIED by writing 2 to STATUS (W1C)
    ldi r1, 0x02
    st.b r11, r1
    ldi64 r0, 0xFFFFFFFFFFFFFFFF         ; TRUE, every bit set
    subi r14, 8
    str r14, r0
    ret.l
.resdnq_no:
    ldi r0, 0                            ; FALSE
    subi r14, 8
    str r14, r0
    ret.l

; RESIZE-REQUEST ( cols rows -- )  request terminal resize from host
;   Writes REQ_COLS and REQ_ROWS, then sets CTRL.REQ_RESIZE=1.
;   Poll RESIZED? for acceptance or RESIZE-DENIED? for denial.
w_resize_request:
    ; Pop rows
    ldn r0, r14
    addi r14, 8
    ; Pop cols
    ldn r1, r14
    addi r14, 8
    ; Write REQ_COLS (16-bit LE)
    ldi64 r11, 0xFFFF_FF00_0000_0016    ; UART_GEOM_BASE + 0x06 = REQ_COLS_LO
    mov r13, r1
    st.b r11, r13                        ; low byte
    inc r11
    lsri r13, 8
    st.b r11, r13                        ; high byte
    ; Write REQ_ROWS (16-bit LE)
    ldi64 r11, 0xFFFF_FF00_0000_0018    ; UART_GEOM_BASE + 0x08 = REQ_ROWS_LO
    mov r13, r0
    st.b r11, r13                        ; low byte
    inc r11
    lsri r13, 8
    st.b r11, r13                        ; high byte
    ; Set CTRL.REQ_RESIZE (bit 1)
    ldi64 r11, 0xFFFF_FF00_0000_0015    ; CTRL
    ld.b r13, r11
    ori r13, 0x02
    st.b r11, r13
    ret.l

; =====================================================================
;  Multicore — Secondary Core Entry, IPI Handler, Worker Loop
; =====================================================================
;
;  All cores boot at 0x0000.  Core 0 runs the normal BIOS.  Cores 1-3
;  jump here, set up their per-core stacks, install the IVT, enable
;  interrupts, and enter IDL waiting for an IPI.
;
;  The IPI handler takes a job only from a full core: the 64-bit message
;  (an XT to execute) that the mailbox copied from the sender's data word.
;  Any other signal, a chiplet port's doorbell or a microcore's, is a
;  wake-up that tells the worker to look at its queues.  The handler
;  acknowledges every sender pending when it ran, so no signal it has seen
;  can take it straight back.  If the worker's slot then holds an XT, the
;  worker loop calls it.  When the job returns, faults, aborts or quits,
;  the core clears its slot and re-enters IDL.
;
;  Per-core stack layout (within each core's 64 KiB zone):
;    RSP = zone top (R15, grows down)
;    DSP = zone top - 0x8000 (R14, grows down)
;
;  MMIO addresses:
;    MBOX_BASE   = 0xFFFF_FF00_0000_0500
;    MBOX_DATA   = MBOX_BASE + 0x00 .. 0x07  (8 bytes, 64-bit message)
;    MBOX_SEND   = MBOX_BASE + 0x08  (write target core ID)
;    MBOX_STATUS = MBOX_BASE + 0x09  (read pending bitmask)
;    MBOX_ACK    = MBOX_BASE + 0x0A  (write source core ID to clear)
;
;    SPIN_BASE   = 0xFFFF_FF00_0000_0600
;    SPIN_ACQ(n) = SPIN_BASE + n*4      (read: 0=acquired, 1=busy)
;    SPIN_REL(n) = SPIN_BASE + n*4 + 1  (write: release)
; =====================================================================

secondary_core_entry:
    ; Boot's far transfer runs briefly with R10 as the program counter.  Move
    ; back to the conventional R3 selector before normal code uses R10.
    ldi64 r3, .secondary_core_body
    sep r3
.secondary_core_body:
    ; ---- Set per-core stack bounds and stacks ----
    ; Boot left this worker's 64 KiB zone top Z in R2:
    ;   DS = [Z - 64 KiB + 128, Z - 32 KiB], RS = [Z - 32 KiB + 128, Z].
    ; Write bounds before moving R15 and R14 (R14 via scratch).
    mov r1, r2
    ldi64 r11, 0x10000
    sub r1, r11                       ; Z - 64 KiB
    ldi r7, 128
    add r1, r7                        ; DS_FLOOR = Z - 64 KiB + 128
    csrw 0x27, r1
    mov r1, r2
    ldi64 r11, 0x8000
    sub r1, r11                       ; DS_TOP = Z - 32 KiB
    csrw 0x28, r1
    mov r11, r1                       ; keep Z - 32 KiB for R14
    add r1, r7                        ; RS_FLOOR = Z - 32 KiB + 128
    csrw 0x29, r1
    mov r1, r2                        ; RS_TOP = Z
    csrw 0x2A, r1
    mov r15, r2
    mov r14, r11

    ; ---- Set up UART base and subroutine pointers (for any I/O) ----
    ; [Phase 5] R4/R5/R6 point to SEP-dispatched routines. Each core
    ; has its own register file, so sep r4 on core N uses core N's R4.
    ; After the first sep r3 return, R4 freezes at the br trampoline;
    ; subsequent sep r4 calls re-enter correctly via the branch.
    ldi64 r8, 0xFFFF_FF00_0000_0000
    ldi64 r4, emit_char
    ldi64 r5, key_char
    ldi64 r6, print_hex_byte

    ; R19 = TX ring buffer descriptor (shared with core 0)
    ldi64 r11, tx_ring
    mov   r19, r11

    ; Phase 3: JIT NEXT/EXIT dispatch registers
    ldi64 r11, forth_next
    mov   r16, r11
    ldi64 r11, forth_exit
    mov   r17, r11

    ; ---- Install IVT (same table as core 0 — shared) ----
    ldi64 r0, ivt_table
    csrw 0x04, r0

    ; ---- Clear the per-core worker XT slot ----
    csrr r0, 0x20                       ; core ID
    ldi r1, 3                           ; shift = log2(8)
    shl r0, r1                          ; core_id * 8
    ldi64 r11, worker_xt_table
    add r11, r0
    ldi r1, 0
    str r11, r1                         ; worker_xt[core_id] = 0

    ; ---- Enable interrupts and enter idle ----
    ei

secondary_idle_loop:
    idl                                 ; sleep until IPI

    ; ---- Woken by IPI — check if we have an XT to execute ----
    csrr r0, 0x20                       ; core ID
    ldi r1, 3
    shl r0, r1
    ldi64 r11, worker_xt_table
    add r11, r0
    ldn r0, r11                         ; R0 = worker_xt[core_id]
    cmpi r0, 0
    lbreq secondary_idle_loop           ; spurious wake, re-idle

    ; ---- Execute the XT ----
    ; R11 points to our worker_xt slot — save it on return stack
    ; (push BEFORE reset so we can place it at the very bottom of RSP)

    ; Reset stacks before executing worker XT (compute DSP in scratch)
    mov r15, r2                         ; RSP = zone top
    mov r11, r2
    ldi64 r12, 0x8000
    sub r11, r12
    mov r14, r11                        ; DSP = zone top - 0x8000

    ; Re-compute our worker_xt slot address (R11 was clobbered above)
    csrr r1, 0x20                       ; core ID
    ldi r7, 3
    shl r1, r7                          ; core_id * 8
    ldi64 r11, worker_xt_table
    add r11, r1                         ; R11 → worker_xt[core_id]

    ; Push slot pointer on return stack (so call.l's ret can't clobber it)
    subi r15, 8
    str r15, r11                        ; save on stack

    ; Call the XT (it's a Forth execution token = code address)
    call.l r0

    ; Worker returned — retrieve slot pointer and clear it
    ldn r11, r15
    addi r15, 8
    ldi r1, 0
    str r11, r1                         ; worker_xt[core_id] = 0

    ; Worker returned — go back to idle
    lbr secondary_idle_loop

; =====================================================================
;  IPI Interrupt Handler (IVT slot 8)
; =====================================================================
;  Called when this core receives an inter-processor interrupt.  CSR MBOX
;  gives the whole pending mask, one bit for each participant: the full
;  cores are IDs 0 to NUM_FULL - 1, the microcores and chiplet ports follow.
;  When a full core is among the senders, the job is the 64-bit message
;  (an XT) the mailbox copied into this core's data word, and it goes into
;  worker_xt_table for secondary_idle_loop to pick up.  Every other signal
;  is a wake-up.  The handler then acknowledges each sender in the mask it
;  read, the job's and the wake-ups' alike, and returns.  The IPI line
;  stays raised while any signal is pending, so a sender left pending would
;  take the core straight back into this handler.
;
;  Core 0 runs the Forth REPL with interrupts masked, so this handler
;  does not run there: an IPI to core 0 is a wake-up that idle_until
;  acknowledges.
; =====================================================================
ipi_handler:
    ; ---- Save registers we'll use ----
    subi r15, 8
    str r15, r0
    subi r15, 8
    str r15, r1
    subi r15, 8
    str r15, r7
    subi r15, 8
    str r15, r9
    subi r15, 8
    str r15, r11
    subi r15, 8
    str r15, r12

    csrr r7, 0x22                       ; R7 = pending mask (CSR MBOX)

    ; ---- A job comes only from a full core ----
    ldi64 r11, 0xFFFF_FF00_0000_0348    ; SysInfo NUM_FULL
    ldn r9, r11
    ldi r1, 1
    shl r1, r9
    subi r1, 1                          ; R1 = the full cores' bits
    and r1, r7
    cmpi r1, 0
    breq .ipi_acknowledge

    ; ---- Read 64-bit message (XT) from MBOX_DATA ----
    ldi64 r11, 0xFFFF_FF00_0000_0500    ; MBOX_DATA base
    ; Read 8 bytes (little-endian 64-bit value)
    ldi r0, 0                           ; accumulator
    ldi r12, 0                          ; byte index
.ipi_read_data:
    mov r1, r11
    add r1, r12
    ld.b r1, r1                         ; byte[i]
    ; shift byte into position: r1 << (r12 * 8)
    mov r9, r12
    lsli r9, 3                          ; r9 = byte_index * 8
    shl r1, r9                          ; r1 = byte << (i*8)
    or r0, r1                           ; accumulate
    addi r12, 1
    cmpi r12, 8
    brne .ipi_read_data

    ; ---- Store XT in worker_xt_table[my_core_id] ----
    csrr r1, 0x20                       ; my core ID
    lsli r1, 3                          ; core_id * 8
    ldi64 r11, worker_xt_table
    add r11, r1
    str r11, r0                         ; worker_xt[core_id] = XT

    ; ---- Acknowledge every sender in R7, lowest ID first ----
.ipi_acknowledge:
    ldi64 r11, 0xFFFF_FF00_0000_050A    ; MBOX_ACK
.ipi_acknowledge_next:
    cmpi r7, 0
    breq ipi_handler_done
    ctz r9, r7                          ; R9 = lowest pending sender
    st.b r11, r9
    mov r0, r7
    subi r0, 1
    and r7, r0                          ; clear that sender's bit
    br .ipi_acknowledge_next

ipi_handler_done:
    ; ---- Restore registers ----
    ldn r12, r15
    addi r15, 8
    ldn r11, r15
    addi r15, 8
    ldn r9, r15
    addi r15, 8
    ldn r7, r15
    addi r15, 8
    ldn r1, r15
    addi r15, 8
    ldn r0, r15
    addi r15, 8
    ; Return from interrupt
    rti

; Per-core worker XT slots (one 64-bit entry per core, 16 max)
worker_xt_table:
    .dq 0                               ; core 0
    .dq 0                               ; core 1
    .dq 0                               ; core 2
    .dq 0                               ; core 3
    .dq 0                               ; micro-core 4  (cluster 0)
    .dq 0                               ; micro-core 5
    .dq 0                               ; micro-core 6
    .dq 0                               ; micro-core 7
    .dq 0                               ; micro-core 8  (cluster 1)
    .dq 0                               ; micro-core 9
    .dq 0                               ; micro-core 10
    .dq 0                               ; micro-core 11
    .dq 0                               ; micro-core 12 (cluster 2)
    .dq 0                               ; micro-core 13
    .dq 0                               ; micro-core 14
    .dq 0                               ; micro-core 15

; Per-core microcore kernel argument and result tables (16 cores max).
; KERNEL-RUN writes micro_arg_table[core] before signalling; microcore_idle_loop
; writes micro_result_table[core] (kernel return value or negative fault code)
; before clearing worker_xt_table[core].
micro_arg_table:
    .dq 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0
micro_result_table:
    .dq 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0

; =====================================================================
;  Microcore Entry, IVT, Fault/IPI Handlers, and Kernel Runtime (Part 3g/3e)
; =====================================================================
;  Every instruction in this runtime uses only the reduced microcore ISA
;  (no D/Q/T/MEMALU/port I/O/EXT.DICT).  Register convention inside kernels:
;    R2       = this microcore's 4 KiB stack zone top Z (preserved)
;    R3       = PC (PSEL=3)
;    R14      = data-stack spill pointer (starts at R31 = Z - 0x800)
;    R15      = return stack pointer (starts at Z; 2 KiB [Z - 0x800, Z))
;    R20..R27 = 8-slot register-held data stack (R20 = TOS, R21 = NOS, ...)
;    R28      = number of items currently held in R20..R27 (0..8)
;    R29      = innermost DO..LOOP index
;    R30      = innermost DO..LOOP limit
;    R31      = data-stack spill base Z - 0x800 (2 KiB [Z - 0x1000, Z - 0x800))
; =====================================================================

microcore_entry:
    ldi64 r3, .microcore_body
    sep r3
.microcore_body:
    ; Compute 4 KiB stack zone top Z = T - NUM_FULL*64KiB - (COREID - NUM_FULL)*4KiB
    ; where T = min(BANK0_SIZE, 1 MiB).
    ldi64 r11, 0xFFFF_FF00_0000_0308    ; SysInfo BANK0_SIZE
    ldn r2, r11
    ldi64 r11, 0x100000
    cmp r2, r11
    brcc .mc_zone_t_ok
    mov r2, r11
.mc_zone_t_ok:
    ldi64 r11, 0xFFFF_FF00_0000_0348    ; SysInfo NUM_FULL
    ldn r1, r11                         ; R1 = NUM_FULL
    mov r7, r1
    ldi r9, 16
    shl r7, r9                          ; NUM_FULL * 64 KiB
    sub r2, r7                          ; T - NUM_FULL * 64 KiB
    csrr r0, 0x20                       ; R0 = COREID
    sub r0, r1                          ; R0 = micro_idx = COREID - NUM_FULL
    ldi r9, 12
    shl r0, r9                          ; micro_idx * 4 KiB
    sub r2, r0                          ; R2 = Z (zone top)

    ; Set return stack and spill pointers
    mov r15, r2
    ldi64 r11, 0x800
    mov r31, r2
    sub r31, r11                        ; R31 = spill base = Z - 0x800
    mov r14, r31
    ldi r28, 0

    ; Install cluster-shared microcore IVT base (Finding 23)
    ldi64 r0, micro_ivt_table
    csrw 0x04, r0

    ; Clear this microcore's worker slot and result slot
    csrr r0, 0x20
    lsli r0, 3
    ldi64 r11, worker_xt_table
    add r11, r0
    ldi r1, 0
    str r11, r1
    ldi64 r11, micro_result_table
    add r11, r0
    str r11, r1

    ei

microcore_idle_loop:
    idl

    ; Woken by IPI — read worker_xt_table[COREID]
    csrr r0, 0x20
    lsli r0, 3
    ldi64 r11, worker_xt_table
    add r11, r0
    ldn r1, r11                         ; R1 = kernel XT
    cmpi r1, 0
    lbreq microcore_idle_loop

    ; Verify kernel magic header before entering register-stack code:
    ;   [xt+0..1] == 0x0830 (br +8), [xt+2..9] == "KRNLMP64", [xt+10] == 0xFF
    mov r10, r1                         ; save XT
    mov r9, r11                         ; save &worker_xt_table[COREID]
    ld.h r7, r10
    ldi64 r12, 0x0830
    cmp r7, r12
    lbrne .mc_reject_non_kernel
    mov r12, r10
    addi r12, 2
    ; Read 8-byte magic byte-by-byte (xt+2 need not be 8-byte aligned)
    ldi r7, 0
    ldi r13, 0
.mc_magic_loop:
    mov r11, r12
    add r11, r13
    ld.b r11, r11
    mov r0, r13
    lsli r0, 3
    shl r11, r0
    or r7, r11
    addi r13, 1
    cmpi r13, 8
    brne .mc_magic_loop
    ldi64 r12, 0x4B524E4C4D503634
    cmp r7, r12
    lbrne .mc_reject_non_kernel
    mov r12, r10
    addi r12, 10
    ld.b r7, r12
    ldi r12, 0xFF
    cmp r7, r12
    lbrne .mc_reject_non_kernel

    ; Fresh stacks and register-held data stack with initial argument in R20
    mov r15, r2
    ldi64 r11, 0x800
    mov r31, r2
    sub r31, r11
    mov r14, r31
    csrr r0, 0x20
    lsli r0, 3
    ldi64 r11, micro_arg_table
    add r11, r0
    ldn r20, r11                        ; R20 = caller argument (TOS)
    ldi r21, 0
    ldi r22, 0
    ldi r23, 0
    ldi r24, 0
    ldi r25, 0
    ldi r26, 0
    ldi r27, 0
    ldi r28, 1                          ; depth = 1
    ldi r29, 0
    ldi r30, 0

    ; Save &worker_xt_table[COREID] on return stack
    subi r15, 8
    str r15, r9

    ; Enter compiled kernel body at xt + 11
    mov r0, r10
    addi r0, 11
    call.l r0

    ; Kernel returned: publish R20 (or 0 if stack is empty) to micro_result_table[COREID]
    ldi r1, 0
    cmpi r28, 0
    brne .mc_has_result
    cmp r14, r31
    breq .mc_store_result
.mc_has_result:
    mov r1, r20
.mc_store_result:
    csrr r0, 0x20
    lsli r0, 3
    ldi64 r11, micro_result_table
    add r11, r0
    str r11, r1

    ; Clear worker_xt_table[COREID] and return to idle
    ldn r11, r15
    addi r15, 8
    ldi r1, 0
    str r11, r1
    lbr microcore_idle_loop

.mc_reject_non_kernel:
    ; Refused non-kernel XT dispatched to microcore: report -21 and clear slot
    csrr r0, 0x20
    lsli r0, 3
    ldi64 r11, micro_result_table
    add r11, r0
    ldi64 r1, 0xFFFFFFFFFFFFFFEB        ; -21 (ILLEGAL_OP)
    str r11, r1
    ldi r1, 0
    str r9, r1
    lbr microcore_idle_loop

; Microcore IPI handler (IVT slot 8) — uses MMIO mailbox so it works identically
; on RTL (which has no CSR mailbox path on microcores) and on the emulator.
micro_ipi_handler:
    subi r15, 8
    str r15, r0
    subi r15, 8
    str r15, r1
    subi r15, 8
    str r15, r7
    subi r15, 8
    str r15, r9
    subi r15, 8
    str r15, r11
    subi r15, 8
    str r15, r12

    ; Read pending bits: MMIO MBOX_STATUS (bits 0..7) OR CSR MBOX (0 on RTL, full mask on emu)
    ldi64 r11, 0xFFFF_FF00_0000_0509    ; MBOX_STATUS
    ld.b r7, r11
    csrr r0, 0x22
    or r7, r0

    ; Only a full core (IDs 0..NUM_FULL-1) dispatches a kernel XT
    ldi64 r11, 0xFFFF_FF00_0000_0348    ; SysInfo NUM_FULL
    ldn r9, r11
    ldi r1, 1
    shl r1, r9
    subi r1, 1
    and r1, r7
    cmpi r1, 0
    breq .mc_ipi_ack

    ; Read 64-bit XT from MMIO MBOX_DATA (0x500..0x507)
    ldi64 r11, 0xFFFF_FF00_0000_0500
    ldi r0, 0
    ldi r12, 0
.mc_ipi_read:
    mov r1, r11
    add r1, r12
    ld.b r1, r1
    mov r9, r12
    lsli r9, 3
    shl r1, r9
    or r0, r1
    addi r12, 1
    cmpi r12, 8
    brne .mc_ipi_read

    ; Store XT into worker_xt_table[COREID]
    csrr r1, 0x20
    lsli r1, 3
    ldi64 r11, worker_xt_table
    add r11, r1
    str r11, r0

.mc_ipi_ack:
    ldi64 r11, 0xFFFF_FF00_0000_050A    ; MBOX_ACK
.mc_ipi_ack_loop:
    cmpi r7, 0
    breq .mc_ipi_done
    ctz r9, r7
    st.b r11, r9
    mov r0, r7
    subi r0, 1
    and r7, r0
    br .mc_ipi_ack_loop

.mc_ipi_done:
    ldn r12, r15
    addi r15, 8
    ldn r11, r15
    addi r15, 8
    ldn r9, r15
    addi r15, 8
    ldn r7, r15
    addi r15, 8
    ldn r1, r15
    addi r15, 8
    ldn r0, r15
    addi r15, 8
    rti

micro_noop_irq:
    rti

; Microcore fault handler: map IVEC_ID to negative Forth result code, store in
; micro_result_table[COREID], clear worker_xt_table[COREID], reset stacks, and
; resume microcore_idle_loop with interrupts enabled.
micro_fault_handler:
    csrr r0, 0x24                       ; CSR_IVEC_ID
    ldi64 r1, 0xFFFFFFFFFFFFFFEB        ; default -21 (ILLEGAL_OP)
    cmpi r0, 3                          ; IVEC_ALIGN_FAULT
    brne .mcf_not_align
    ldi64 r1, 0xFFFFFFFFFFFFFFE9        ; -23
    br .mcf_record
.mcf_not_align:
    cmpi r0, 4                          ; IVEC_DIV_ZERO
    brne .mcf_not_div0
    ldi64 r1, 0xFFFFFFFFFFFFFFF6        ; -10
    br .mcf_record
.mcf_not_div0:
    cmpi r0, 5                          ; IVEC_BUS_FAULT
    brne .mcf_not_bus
    ldi64 r1, 0xFFFFFFFFFFFFFFF7        ; -9
    br .mcf_record
.mcf_not_bus:
    cmpi r0, 15                         ; IVEC_PRIV_FAULT
    brne .mcf_record
    ldi64 r1, 0xFFFFFFFFFFFFFFEA        ; -22
.mcf_record:
    ldi r7, 0
    csrw 0x6D, r7                       ; ensure cluster supervisor mode
    csrr r0, 0x20                       ; COREID
    lsli r0, 3
    ldi64 r11, micro_result_table
    add r11, r0
    str r11, r1                         ; store negative fault code
    ldi64 r11, worker_xt_table
    add r11, r0
    ldi r7, 0
    str r11, r7                         ; mark idle
    ; Reset stacks & register cache
    mov r15, r2
    ldi64 r11, 0x800
    mov r31, r2
    sub r31, r11
    mov r14, r31
    ldi r28, 0
    ei
    ldi64 r3, microcore_idle_loop
    sep r3

micro_ivt_table:
    .dq 0                               ; [0] RESET
    .dq micro_fault_handler             ; [1] NMI
    .dq micro_fault_handler             ; [2] ILLEGAL_OP
    .dq micro_fault_handler             ; [3] ALIGN_FAULT
    .dq micro_fault_handler             ; [4] DIV_ZERO
    .dq micro_fault_handler             ; [5] BUS_FAULT
    .dq micro_fault_handler             ; [6] SW_TRAP
    .dq micro_noop_irq                  ; [7] TIMER
    .dq micro_ipi_handler               ; [8] IPI
    .dq micro_fault_handler             ; [9] reserved
    .dq micro_fault_handler             ; [10] reserved
    .dq micro_fault_handler             ; [11] STACK_FAULT
    .dq micro_fault_handler             ; [12] reserved
    .dq micro_fault_handler             ; [13] reserved
    .dq micro_fault_handler             ; [14] reserved
    .dq micro_fault_handler             ; [15] PRIV_FAULT

; =====================================================================
;  Microcore Register-Stack Kernel Runtime Helpers (100% microcore ISA)
; =====================================================================

_krn_stack_fault:
    illegal

; Push R0 onto register stack R20..R27 (spills R27 to [R14-8] only if R28==8).
; Clobbers: R11, R13.  Preserves R0, R1, R7, R9, R10, R12, R29, R30, R31.
_krn_push_r0:
    cmpi r28, 8
    brne .kpush_no_spill
    ldi64 r11, 0x1000
    mov r13, r2
    sub r13, r11                        ; R13 = Z - 0x1000 (spill floor)
    cmp r14, r13                        ; C=0 => R14 < floor, Z=1 => R14 == floor
    lbreq _krn_stack_fault
    lbrcc _krn_stack_fault
    subi r14, 8
    str r14, r27
    br .kpush_shift
.kpush_no_spill:
    addi r28, 1
.kpush_shift:
    mov r27, r26
    mov r26, r25
    mov r25, r24
    mov r24, r23
    mov r23, r22
    mov r22, r21
    mov r21, r20
    mov r20, r0
    ret.l

; Pop TOS (R20) into R0, shifting R21..R27 up (refills R27 from R14 if spilled).
; Clobbers: R0, R11.  Preserves R1, R7, R9, R10, R12, R13, R29, R30, R31.
_krn_pop_r0:
    cmpi r28, 0
    brne .kpop_ok
    cmp r14, r31
    lbreq _krn_stack_fault              ; stack underflow
.kpop_ok:
    mov r0, r20
    mov r20, r21
    mov r21, r22
    mov r22, r23
    mov r23, r24
    mov r24, r25
    mov r25, r26
    mov r26, r27
    cmp r14, r31                        ; C=1 => R14 >= R31 (no spilled cells)
    brcs .kpop_no_refill
    ldn r27, r14
    addi r14, 8
    ret.l
.kpop_no_refill:
    subi r28, 1
    ret.l

; Pop TOS -> R1, NOS -> R0.
_krn_pop2_r0_r1:
    ldi64 r11, _krn_pop_r0
    call.l r11
    mov r1, r0
    ldi64 r11, _krn_pop_r0
    call.l r11
    ret.l

; --- Stack manipulation ---
_krn_dup:
    cmpi r28, 0
    lbreq _krn_stack_fault
    mov r0, r20
    lbr _krn_push_r0

_krn_drop:
    lbr _krn_pop_r0

_krn_swap:
    cmpi r28, 2
    lbrcc _krn_stack_fault
    mov r0, r20
    mov r20, r21
    mov r21, r0
    ret.l

_krn_over:
    cmpi r28, 2
    lbrcc _krn_stack_fault
    mov r0, r21
    lbr _krn_push_r0

_krn_rot:
    cmpi r28, 3
    lbrcc _krn_stack_fault
    mov r0, r22
    mov r22, r21
    mov r21, r20
    mov r20, r0
    ret.l

_krn_neg_rot:
    cmpi r28, 3
    lbrcc _krn_stack_fault
    mov r0, r20
    mov r20, r21
    mov r21, r22
    mov r22, r0
    ret.l

_krn_nip:
    cmpi r28, 2
    lbrcc _krn_stack_fault
    mov r1, r20
    ldi64 r11, _krn_pop_r0
    call.l r11
    mov r20, r1
    ret.l

_krn_tuck:
    ldi64 r11, _krn_swap
    call.l r11
    lbr _krn_over

_krn_qdup:
    cmpi r28, 0
    lbreq _krn_stack_fault
    cmpi r20, 0
    breq .kqdup_done
    mov r0, r20
    lbr _krn_push_r0
.kqdup_done:
    ret.l

_krn_2dup:
    ldi64 r11, _krn_over
    call.l r11
    lbr _krn_over

_krn_2drop:
    ldi64 r11, _krn_pop_r0
    call.l r11
    lbr _krn_pop_r0

_krn_2swap:
    cmpi r28, 4
    lbrcc _krn_stack_fault
    mov r0, r20
    mov r20, r22
    mov r22, r0
    mov r0, r21
    mov r21, r23
    mov r23, r0
    ret.l

_krn_2over:
    cmpi r28, 4
    lbrcc _krn_stack_fault
    mov r0, r23
    ldi64 r11, _krn_push_r0
    call.l r11
    mov r0, r23                         ; was r22 before push
    lbr _krn_push_r0

_krn_pick:
    ldi64 r11, _krn_pop_r0              ; R0 = u
    call.l r11
    cmp r0, r28
    brcc .kpick_in_regs                 ; C=0 => u < R28
    cmpi r28, 8
    lbrne _krn_stack_fault              ; no spilled cells => out of range
    ldi64 r11, 264                      ; max 8 regs + 256 spilled cells
    cmp r0, r11
    lbrcs _krn_stack_fault              ; u >= 264 => out of range
    subi r0, 8
    lsli r0, 3
    add r0, r14
    cmp r0, r31
    lbrcs _krn_stack_fault              ; addr >= R31 => out of range
    ldn r0, r0
    lbr _krn_push_r0
.kpick_in_regs:
    cmpi r0, 0
    brne .kpick1
    mov r0, r20
    lbr _krn_push_r0
.kpick1:
    cmpi r0, 1
    brne .kpick2
    mov r0, r21
    lbr _krn_push_r0
.kpick2:
    cmpi r0, 2
    brne .kpick3
    mov r0, r22
    lbr _krn_push_r0
.kpick3:
    cmpi r0, 3
    brne .kpick4
    mov r0, r23
    lbr _krn_push_r0
.kpick4:
    cmpi r0, 4
    brne .kpick5
    mov r0, r24
    lbr _krn_push_r0
.kpick5:
    cmpi r0, 5
    brne .kpick6
    mov r0, r25
    lbr _krn_push_r0
.kpick6:
    cmpi r0, 6
    brne .kpick7
    mov r0, r26
    lbr _krn_push_r0
.kpick7:
    mov r0, r27
    lbr _krn_push_r0

_krn_depth:
    mov r0, r31
    sub r0, r14
    lsri r0, 3
    add r0, r28
    lbr _krn_push_r0

; --- Arithmetic & Bitwise ---
_krn_plus:
    ldi64 r11, _krn_pop2_r0_r1
    call.l r11
    add r0, r1
    lbr _krn_push_r0

_krn_minus:
    ldi64 r11, _krn_pop2_r0_r1
    call.l r11
    sub r0, r1
    lbr _krn_push_r0

_krn_star:
    ldi64 r11, _krn_pop2_r0_r1
    call.l r11
    mul r0, r1
    lbr _krn_push_r0

_krn_slash:
    ldi64 r11, _krn_pop2_r0_r1
    call.l r11
    mov r7, r0
    div r7, r1                          ; R7 = quot, R0 = rem
    mov r0, r7
    lbr _krn_push_r0

_krn_mod:
    ldi64 r11, _krn_pop2_r0_r1
    call.l r11
    mod r0, r1
    lbr _krn_push_r0

_krn_slashmod:
    ldi64 r11, _krn_pop2_r0_r1
    call.l r11
    mov r7, r0
    div r7, r1                          ; R7 = quot, R0 = rem
    ldi64 r11, _krn_push_r0             ; push rem (NOS)
    call.l r11
    mov r0, r7
    lbr _krn_push_r0                    ; push quot (TOS)

_krn_negate:
    cmpi r28, 0
    lbreq _krn_stack_fault
    neg r20, r20
    ret.l

_krn_abs:
    cmpi r28, 0
    lbreq _krn_stack_fault
    mov r0, r20
    ldi r1, 63
    shr r0, r1
    cmpi r0, 0
    breq .kabs_done
    neg r20, r20
.kabs_done:
    ret.l

_krn_min:
    ldi64 r11, _krn_pop2_r0_r1          ; R0=a, R1=b
    call.l r11
    mov r7, r0
    mov r9, r1
    cmp r7, r9
    csrr r0, 0x00
    mov r1, r0
    lsri r1, 2
    andi r1, 1
    lsri r0, 3
    andi r0, 1
    xor r1, r0
    cmpi r1, 0
    brne .kmin_a                        ; a < b
    mov r0, r9
    lbr _krn_push_r0
.kmin_a:
    mov r0, r7
    lbr _krn_push_r0

_krn_max:
    ldi64 r11, _krn_pop2_r0_r1          ; R0=a, R1=b
    call.l r11
    mov r7, r0
    mov r9, r1
    cmp r7, r9
    csrr r0, 0x00
    mov r1, r0
    lsri r1, 2
    andi r1, 1
    lsri r0, 3
    andi r0, 1
    xor r1, r0
    cmpi r1, 0
    breq .kmax_a                        ; a >= b
    mov r0, r9
    lbr _krn_push_r0
.kmax_a:
    mov r0, r7
    lbr _krn_push_r0

_krn_1plus:
    cmpi r28, 0
    lbreq _krn_stack_fault
    addi r20, 1
    ret.l

_krn_1minus:
    cmpi r28, 0
    lbreq _krn_stack_fault
    subi r20, 1
    ret.l

_krn_2star:
    cmpi r28, 0
    lbreq _krn_stack_fault
    lsli r20, 1
    ret.l

_krn_2slash:
    cmpi r28, 0
    lbreq _krn_stack_fault
    asri r20, 1
    ret.l

_krn_cell_plus:
    cmpi r28, 0
    lbreq _krn_stack_fault
    addi r20, 8
    ret.l

_krn_cells:
    cmpi r28, 0
    lbreq _krn_stack_fault
    lsli r20, 3
    ret.l

_krn_and:
    ldi64 r11, _krn_pop2_r0_r1
    call.l r11
    and r0, r1
    lbr _krn_push_r0

_krn_or:
    ldi64 r11, _krn_pop2_r0_r1
    call.l r11
    or r0, r1
    lbr _krn_push_r0

_krn_xor:
    ldi64 r11, _krn_pop2_r0_r1
    call.l r11
    xor r0, r1
    lbr _krn_push_r0

_krn_invert:
    cmpi r28, 0
    lbreq _krn_stack_fault
    ldi64 r0, 0xFFFFFFFFFFFFFFFF
    xor r20, r0
    ret.l

_krn_lshift:
    ldi64 r11, _krn_pop2_r0_r1
    call.l r11
    shl r0, r1
    lbr _krn_push_r0

_krn_rshift:
    ldi64 r11, _krn_pop2_r0_r1
    call.l r11
    shr r0, r1
    lbr _krn_push_r0

; --- Comparisons & Flags ---
_krn_equal:
    ldi64 r11, _krn_pop2_r0_r1
    call.l r11
    cmp r0, r1
    ldi r0, 0
    brne .keq_push
    dec r0
.keq_push:
    lbr _krn_push_r0

_krn_not_equal:
    ldi64 r11, _krn_pop2_r0_r1
    call.l r11
    cmp r0, r1
    ldi r0, 0
    breq .kne_push
    dec r0
.kne_push:
    lbr _krn_push_r0

_krn_less:
    ldi64 r11, _krn_pop2_r0_r1
    call.l r11
    cmp r0, r1
    csrr r7, 0x00
    mov r11, r7
    lsri r11, 2
    andi r11, 1
    lsri r7, 3
    andi r7, 1
    xor r7, r11
    ldi r0, 0
    cmpi r7, 0
    breq .klt_push
    dec r0
.klt_push:
    lbr _krn_push_r0

_krn_greater:
    ldi64 r11, _krn_pop2_r0_r1
    call.l r11
    cmp r1, r0                          ; b < a <=> a > b
    csrr r7, 0x00
    mov r11, r7
    lsri r11, 2
    andi r11, 1
    lsri r7, 3
    andi r7, 1
    xor r7, r11
    ldi r0, 0
    cmpi r7, 0
    breq .kgt_push
    dec r0
.kgt_push:
    lbr _krn_push_r0

_krn_lte:
    ldi64 r11, _krn_greater
    call.l r11
    lbr _krn_invert

_krn_gte:
    ldi64 r11, _krn_less
    call.l r11
    lbr _krn_invert

_krn_u_lt:
    ldi64 r11, _krn_pop2_r0_r1
    call.l r11
    cmp r0, r1
    ldi r0, 0
    brcs .kult_push
    dec r0
.kult_push:
    lbr _krn_push_r0

_krn_u_gt:
    ldi64 r11, _krn_pop2_r0_r1
    call.l r11
    cmp r1, r0
    ldi r0, 0
    brcs .kugt_push
    dec r0
.kugt_push:
    lbr _krn_push_r0

_krn_0eq:
    cmpi r28, 0
    lbreq _krn_stack_fault
    ldi r0, 0
    cmpi r20, 0
    brne .k0eq_done
    dec r0
.k0eq_done:
    mov r20, r0
    ret.l

_krn_0ne:
    cmpi r28, 0
    lbreq _krn_stack_fault
    ldi r0, 0
    cmpi r20, 0
    breq .k0ne_done
    dec r0
.k0ne_done:
    mov r20, r0
    ret.l

_krn_0lt:
    cmpi r28, 0
    lbreq _krn_stack_fault
    mov r0, r20
    ldi r1, 63
    sar r0, r1                          ; sign-extend bit 63 to 0 or -1
    mov r20, r0
    ret.l

_krn_0gt:
    cmpi r28, 0
    lbreq _krn_stack_fault
    ldi r0, 0
    cmpi r20, 0
    breq .k0gt_done
    mov r1, r20
    ldi r7, 63
    shr r1, r7
    cmpi r1, 0
    brne .k0gt_done
    dec r0
.k0gt_done:
    mov r20, r0
    ret.l

_krn_true:
    ldi64 r0, 0xFFFFFFFFFFFFFFFF
    lbr _krn_push_r0

_krn_false:
    ldi r0, 0
    lbr _krn_push_r0

; --- Memory & SPAD ---
_krn_fetch:
    cmpi r28, 0
    lbreq _krn_stack_fault
    ldn r20, r20
    ret.l

_krn_store:
    ldi64 r11, _krn_pop2_r0_r1          ; R0=val, R1=addr
    call.l r11
    str r1, r0
    ret.l

_krn_plus_store:
    ldi64 r11, _krn_pop2_r0_r1          ; R0=n, R1=addr
    call.l r11
    ldn r7, r1
    add r7, r0
    str r1, r7
    ret.l

_krn_cfetch:
    cmpi r28, 0
    lbreq _krn_stack_fault
    ld.b r20, r20
    ret.l

_krn_cstore:
    ldi64 r11, _krn_pop2_r0_r1          ; R0=c, R1=addr
    call.l r11
    st.b r1, r0
    ret.l

_krn_wfetch:
    cmpi r28, 0
    lbreq _krn_stack_fault
    ld.h r20, r20
    ret.l

_krn_wstore:
    ldi64 r11, _krn_pop2_r0_r1
    call.l r11
    st.h r1, r0
    ret.l

_krn_lfetch:
    cmpi r28, 0
    lbreq _krn_stack_fault
    ld.w r20, r20
    ret.l

_krn_lstore:
    ldi64 r11, _krn_pop2_r0_r1
    call.l r11
    st.w r1, r0
    ret.l

_krn_spad:
    ldi64 r0, 0xFFFF_FE00_0000_0000
    lbr _krn_push_r0

; --- Core, Cluster, Barrier, Spinlock, Cluster MPU ---
_krn_coreid:
    csrr r0, 0x20
    lbr _krn_push_r0

_krn_ncores:
    csrr r0, 0x21
    lbr _krn_push_r0

_krn_n_full:
    ldi64 r11, 0xFFFF_FF00_0000_0348
    ldn r0, r11
    lbr _krn_push_r0

_krn_micro_q:
    cmpi r28, 0
    lbreq _krn_stack_fault
    ldi64 r11, 0xFFFF_FF00_0000_0348
    ldn r1, r11
    cmp r20, r1
    ldi r0, 0
    brcc .kmicroq_done
    dec r0
.kmicroq_done:
    mov r20, r0
    ret.l

_krn_barrier_arrive:
    ldi r0, 1
    csrw 0x74, r0
    ret.l

_krn_barrier_status:
    csrr r0, 0x75
    lbr _krn_push_r0

_krn_spin_fetch:
    cmpi r28, 0
    lbreq _krn_stack_fault
    mov r0, r20
    lsli r0, 2
    ldi64 r11, 0xFFFF_FF00_0000_0600
    add r11, r0
    ld.b r20, r11
    ret.l

_krn_spin_release:
    ldi64 r11, _krn_pop_r0
    call.l r11
    lsli r0, 2
    ldi64 r11, 0xFFFF_FF00_0000_0600
    add r11, r0
    addi r11, 1
    ldi r1, 1
    st.b r11, r1
    ret.l

_krn_cl_priv_store:
    ldi64 r11, _krn_pop_r0
    call.l r11
    csrw 0x6D, r0
    ret.l

_krn_cl_priv_fetch:
    csrr r0, 0x6D
    lbr _krn_push_r0

_krn_cl_mpu_base_store:
    ldi64 r11, _krn_pop_r0
    call.l r11
    csrw 0x6E, r0
    ret.l

_krn_cl_mpu_base_fetch:
    csrr r0, 0x6E
    lbr _krn_push_r0

_krn_cl_mpu_limit_store:
    ldi64 r11, _krn_pop_r0
    call.l r11
    csrw 0x6F, r0
    ret.l

_krn_cl_mpu_limit_fetch:
    csrr r0, 0x6F
    lbr _krn_push_r0

; --- Loop Helpers (innermost loop index in R29, limit in R30) ---
_krn_do_enter:
    ldn r10, r15                        ; save return addr in R10
    addi r15, 8
    subi r15, 8
    str r15, r30                        ; save outer limit
    subi r15, 8
    str r15, r29                        ; save outer index
    ldi64 r11, _krn_pop_r0
    call.l r11
    mov r29, r0                         ; R29 = index (TOS)
    ldi64 r11, _krn_pop_r0
    call.l r11
    mov r30, r0                         ; R30 = limit (NOS)
    subi r15, 8
    str r15, r10
    ret.l

_krn_do_exit:
    ldn r10, r15                        ; save return addr in R10
    addi r15, 8
    ldn r29, r15                        ; restore outer index
    addi r15, 8
    ldn r30, r15                        ; restore outer limit
    addi r15, 8
    subi r15, 8
    str r15, r10
    ret.l

_krn_i:
    mov r0, r29
    lbr _krn_push_r0

_krn_j:
    ; [R15+0] = return address of _krn_j; [R15+8] = outer R29
    mov r11, r15
    addi r11, 8
    ldn r0, r11
    lbr _krn_push_r0

; --- Cluster Hardware CRC & SHA-256 Kernel Primitives ---
_krn_crc_init:
    ldi64 r11, _krn_pop_r0
    call.l r11
    cmpi r0, 0
    breq .kcrc_m0
    cmpi r0, 1
    breq .kcrc_m1
    cmpi r0, 2
    breq .kcrc_m2
    cmpi r0, 4
    breq .kcrc_m4
    cmpi r0, 5
    breq .kcrc_m5
    cmpi r0, 6
    breq .kcrc_m6
    illegal
.kcrc_m0:
    crc.mode 0
    br .kcrc_go
.kcrc_m1:
    crc.mode 1
    br .kcrc_go
.kcrc_m2:
    crc.mode 2
    br .kcrc_go
.kcrc_m4:
    crc.mode 4
    br .kcrc_go
.kcrc_m5:
    crc.mode 5
    br .kcrc_go
.kcrc_m6:
    crc.mode 6
.kcrc_go:
    crc.init
    ret.l

_krn_crc_seed:
    ldi64 r11, _krn_pop_r0
    call.l r11
    crc.seed r0, r0
    ret.l

_krn_crc_b:
    ldi64 r11, _krn_pop_r0
    call.l r11
    crc.b r0, r0
    ret.l

_krn_crc_q:
    ldi64 r11, _krn_pop_r0
    call.l r11
    crc.q r0, r0
    ret.l

_krn_crc_fin:
    crc.fin r0, r0
    lbr _krn_push_r0

_krn_crc_finraw:
    crc.finraw r0, r0
    lbr _krn_push_r0

_krn_sha256_init:
    sha.init 0
    ret.l

_krn_sha256_block:
    ldi64 r11, _krn_pop_r0
    call.l r11
    csrw 0x16, r0                       ; TSRC0 = 64-byte block address
    sha.round
    ret.l

_krn_sha256_word:
    ldi64 r11, _krn_pop_r0
    call.l r11
    mov r1, r0
    sha.dout r0, r1
    lbr _krn_push_r0

_krn_sha256_release:
    sha.release
    ret.l

; =====================================================================
;  Host-Side Microcore Kernel Query, Dispatch & Compiler Words (Core 0)
; =====================================================================

; Guard for kernel-only crypto words if invoked directly on a full core.
w_krn_only_trap:
    illegal

; krn_is_kernel: R0 = XT -> R0 = 1 if valid compiled microcore kernel, else 0.
; Preserves R9, R10, R12, R13.  Clobbers R0, R1, R7, R11.
krn_is_kernel:
    subi r15, 8
    str r15, r12
    subi r15, 8
    str r15, r13
    cmpi r0, 0
    breq .kik_no
    mov r12, r0
    ld.h r7, r12
    ldi64 r11, 0x0830
    cmp r7, r11
    brne .kik_no
    addi r12, 2
    ldi r7, 0
    ldi r13, 0
.kik_loop:
    mov r11, r12
    add r11, r13
    ld.b r11, r11
    mov r1, r13
    lsli r1, 3
    shl r11, r1
    or r7, r11
    addi r13, 1
    cmpi r13, 8
    brne .kik_loop
    ldi64 r11, 0x4B524E4C4D503634
    cmp r7, r11
    brne .kik_no
    mov r12, r0
    addi r12, 10
    ld.b r7, r12
    ldi r11, 0xFF
    cmp r7, r11
    brne .kik_no
    ldi r0, 1
    br .kik_ret
.kik_no:
    ldi r0, 0
.kik_ret:
    ldn r13, r15
    addi r15, 8
    ldn r12, r15
    addi r15, 8
    ret.l

; KERNEL? ( xt -- flag )
w_kernel_q:
    ldn r0, r14
    ldi64 r11, krn_is_kernel
    call.l r11
    cmpi r0, 0
    breq .wkq_false
    ldi64 r0, 0xFFFFFFFFFFFFFFFF
.wkq_false:
    str r14, r0
    ret.l

; KERNEL-RUN ( arg xt core -- status )
;   0  = ok, launched
;  -1  = invalid or disabled microcore
;  -2  = xt is not a compiled microcore kernel
;  -3  = microcore is busy
w_kernel_run:
    ldn r12, r14                        ; R12 = core
    addi r14, 8
    ldn r10, r14                        ; R10 = xt
    addi r14, 8
    ldn r13, r14                        ; R13 = arg (slot will receive status)

    ; Check NUM_FULL <= core < NCORES (unsigned)
    ldi64 r11, 0xFFFF_FF00_0000_0348    ; SysInfo NUM_FULL
    ldn r1, r11                         ; R1 = NUM_FULL
    cmp r12, r1
    lbrcc .wkr_bad_core                 ; core < NUM_FULL
    csrr r7, 0x21                       ; NCORES
    cmp r12, r7
    lbrcs .wkr_bad_core                 ; core >= NCORES

    ; Check cluster (core - NUM_FULL) >> 2 is enabled in CLUSTER_EN
    mov r0, r12
    sub r0, r1
    lsri r0, 2                          ; cluster index
    ldi r7, 1
    shl r7, r0
    ldi64 r11, 0xFFFF_FF00_0000_0318    ; SysInfo CLUSTER_EN
    ldn r0, r11
    and r0, r7
    cmpi r0, 0
    lbreq .wkr_bad_core

    ; Check xt is a compiled microcore kernel
    mov r0, r10
    ldi64 r11, krn_is_kernel
    call.l r11
    cmpi r0, 0
    lbreq .wkr_not_kernel

    ; Check worker_xt_table[core] == 0 (idle)
    mov r0, r12
    lsli r0, 3
    ldi64 r11, worker_xt_table
    add r11, r0
    ldn r7, r11
    cmpi r7, 0
    lbrne .wkr_busy

    ; Store arg, clear result, pre-write worker_xt_table[core], send IPI
    ldi64 r7, micro_arg_table
    add r7, r0
    str r7, r13
    ldi64 r7, micro_result_table
    add r7, r0
    ldi r1, 0
    str r7, r1
    str r11, r10                        ; worker_xt_table[core] = xt

    ; Push ( xt core ) and call w_ipi_send
    subi r14, 8
    str r14, r10
    subi r14, 8
    str r14, r12
    ldi64 r11, w_ipi_send
    call.l r11

    ldi r0, 0
    str r14, r0
    ret.l

.wkr_bad_core:
    ldi64 r0, 0xFFFFFFFFFFFFFFFF        ; -1
    str r14, r0
    ret.l
.wkr_not_kernel:
    ldi64 r0, 0xFFFFFFFFFFFFFFFE        ; -2
    str r14, r0
    ret.l
.wkr_busy:
    ldi64 r0, 0xFFFFFFFFFFFFFFFD        ; -3
    str r14, r0
    ret.l

; KERNEL-WAIT ( core -- result )
w_kernel_wait:
    ldn r12, r14                        ; R12 = core
    ldi64 r11, 0xFFFF_FF00_0000_0348    ; NUM_FULL
    ldn r1, r11
    cmp r12, r1
    lbrcc .wkw_bad
    csrr r7, 0x21                       ; NCORES
    cmp r12, r7
    lbrcs .wkw_bad
    mov r9, r12
    sub r9, r1
    lsri r9, 2                          ; cluster index
    ldi r13, 1
    shl r13, r9                         ; cluster bit
    mov r10, r12
    lsli r10, 3                         ; core * 8
.wkw_spin:
    ldi64 r11, 0xFFFF_FF00_0000_0318    ; CLUSTER_EN
    ldn r0, r11
    and r0, r13
    cmpi r0, 0
    lbreq .wkw_bad                      ; cluster disabled while waiting
    ldi64 r11, worker_xt_table
    add r11, r10
    ldn r0, r11
    cmpi r0, 0
    brne .wkw_spin
    ldi64 r11, micro_result_table
    add r11, r10
    ldn r0, r11
    str r14, r0
    ret.l
.wkw_bad:
    ldi64 r0, 0xFFFFFFFFFFFFFFFF        ; -1
    str r14, r0
    ret.l

; KERNEL-STATUS ( core -- xt|0 )
w_kernel_status:
    ldn r0, r14
    csrr r7, 0x21
    cmp r0, r7
    lbrcs .wks_zero
    lsli r0, 3
    ldi64 r11, worker_xt_table
    add r11, r0
    ldn r0, r11
    str r14, r0
    ret.l
.wks_zero:
    ldi r0, 0
    str r14, r0
    ret.l

; KERNEL-RESULT@ ( core -- result )
w_kernel_result_fetch:
    ldn r0, r14
    csrr r7, 0x21
    cmp r0, r7
    lbrcs .wkrf_zero
    lsli r0, 3
    ldi64 r11, micro_result_table
    add r11, r0
    ldn r0, r11
    str r14, r0
    ret.l
.wkrf_zero:
    ldi r0, 0
    str r14, r0
    ret.l

; =====================================================================
;  BIOS JIT Microcore Kernel Compiler (KERNEL: ... ;KERNEL)
; =====================================================================

; Roll back an aborted or errored KERNEL: definition cleanly.
krn_abort_cleanup:
    ldi64 r11, var_kernel_compiling
    ldn r0, r11
    cmpi r0, 0
    breq .kac_done
    ldi r1, 0
    str r11, r1
    ldi64 r11, var_kernel_saved_here
    ldn r0, r11
    cmpi r0, 0
    breq .kac_no_here
    ldi64 r7, var_here
    str r7, r0
    str r11, r1
.kac_no_here:
    ldi64 r11, var_state
    str r11, r1
    ldi64 r11, var_compile_active
    str r11, r1
    ldi64 r11, var_def_entry
    str r11, r1
    ldi64 r11, var_leave_count
    str r11, r1
    ldi64 r11, var_leave_base
    str r11, r1
.kac_done:
    ret.l

; krn_emit_u64: emit 64-bit value R1 little-endian at HERE (8 bytes).
; Preserves R9, R10.  Clobbers R0, R1, R7, R11, R12.
krn_emit_u64:
    ldi64 r11, var_here
    ldn r0, r11
    ldi r7, 8
    ldi64 r11, dict_preflight
    call.l r11
    ldi r12, 0
.ke64_loop:
    st.b r0, r1
    inc r0
    lsri r1, 8
    addi r12, 1
    cmpi r12, 8
    brne .ke64_loop
    ldi64 r11, var_here
    str r11, r0
    ret.l

; krn_emit_call: emit `ldi64 r11, target; call.l r11` (13 bytes, 100% microcore ISA).
; Input: R1 = target address.  Preserves R9, R10.
krn_emit_call:
    subi r15, 8
    str r15, r1
    ldi r1, 0xF0
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x60
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0xB0
    ldi64 r11, compile_byte
    call.l r11
    ldn r1, r15
    addi r15, 8
    ldi64 r11, krn_emit_u64
    call.l r11
    ldi r1, 0x0D                        ; call.l r11
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x0B
    ldi64 r11, compile_byte
    call.l r11
    ret.l

; krn_compile_literal: R1 = 64-bit value -> emit push onto microcore register stack.
krn_compile_literal:
    subi r15, 8
    str r15, r1
    ; Check if 0 <= R1 <= 255 -> compact 3-byte `ldi r0, imm8`
    ldi64 r0, 256
    cmp r1, r0
    brcs .kcl_wide
    ldi r1, 0x60                        ; ldi r0, imm8
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x00
    ldi64 r11, compile_byte
    call.l r11
    ldn r1, r15
    addi r15, 8
    ldi64 r11, compile_byte
    call.l r11
    br .kcl_push
.kcl_wide:
    ldi r1, 0xF0                        ; ldi64 r0, imm64
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x60
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x00
    ldi64 r11, compile_byte
    call.l r11
    ldn r1, r15
    addi r15, 8
    ldi64 r11, krn_emit_u64
    call.l r11
.kcl_push:
    ldi64 r1, _krn_push_r0
    ldi64 r11, krn_emit_call
    call.l r11
    ret.l

; KERNEL: ( "<spaces>name" -- )  begin compiling a microcore kernel word
w_kernel_colon:
    ; Core 0 only
    csrr r0, 0x20
    cmpi r0, 0
    breq .wkc_core0
    illegal
.wkc_core0:
    ; Reject if already compiling
    ldi64 r11, var_state
    ldn r11, r11
    cmpi r11, 0
    breq .wkc_not_compiling
    ldi64 r10, str_nested_def
    ldi64 r11, print_str
    call.l r11
    ldi64 r11, quit_keep_stack
    call.l r11
.wkc_not_compiling:
    ; Save HERE before creating header so errors roll back cleanly
    ldi64 r11, var_here
    ldn r0, r11
    ldi64 r11, var_kernel_saved_here
    str r11, r0

    ; Build dictionary header using w_colon (sets var_def_entry, var_state=1)
    ldi64 r11, w_colon
    call.l r11
    ; If w_colon failed (e.g. no name), var_state stays 0
    ldi64 r11, var_state
    ldn r0, r11
    cmpi r0, 0
    brne .wkc_emit_hdr
    ldi r1, 0
    ldi64 r11, var_kernel_saved_here
    str r11, r1
    ret.l

.wkc_emit_hdr:
    ; Emit 11-byte kernel signature: br +8 (30 08), "KRNLMP64" (8B), illegal (FF)
    ldi r1, 0x30
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x08
    ldi64 r11, compile_byte
    call.l r11
    ldi64 r1, 0x4B524E4C4D503634
    ldi64 r11, krn_emit_u64
    call.l r11
    ldi r1, 0xFF
    ldi64 r11, compile_byte
    call.l r11

    ; Enter kernel compile mode
    ldi r1, 1
    ldi64 r11, var_kernel_compiling
    str r11, r1
    ldi r1, 0
    ldi64 r11, var_leave_base
    str r11, r1
    ldi64 r11, var_leave_count
    str r11, r1
    ret.l

; ;KERNEL (IMMEDIATE) — finish and publish a microcore kernel word
w_semi_kernel:
    ldi64 r11, var_kernel_compiling
    ldn r0, r11
    cmpi r0, 0
    brne .wsk_ok
    ldi64 r10, str_krn_not_compiling
    ldi64 r11, print_str
    call.l r11
    ldi64 r11, quit_keep_stack
    call.l r11
.wsk_ok:
    ldi r1, 0
    ldi64 r11, var_kernel_compiling
    str r11, r1
    ldi64 r11, var_kernel_saved_here
    str r11, r1
    ; Delegate ret.l emission, STATE=0, and dictionary publication to w_semicolon
    lbr w_semicolon

; Reject a forbidden word inside KERNEL: ... ;KERNEL
krn_compile_reject:
    ldi64 r11, krn_abort_cleanup
    call.l r11
    ldi64 r10, str_krn_forbidden
    ldi64 r11, print_str
    call.l r11
    ldi64 r11, quit_keep_stack
    call.l r11

; krn_interp_word: called by interp_found_word when var_kernel_compiling != 0.
;   Input: R9 = dictionary entry, R1 = flags byte.
;   Returns: R0 = 0 (compiled) or R0 = 1, R9 = code pointer to execute (;KERNEL / comments).
krn_interp_word:
    ; Check ;KERNEL and comments (\ and () — execute directly
    ldi64 r0, d_semi_kernel
    cmp r9, r0
    lbreq .kiw_run
    ldi64 r0, d_backslash
    cmp r9, r0
    lbreq .kiw_run
    ldi64 r0, d_paren
    cmp r9, r0
    lbreq .kiw_run

    ; Check admitted IMMEDIATE control-flow / return-stack words
    ldi64 r0, d_if
    cmp r9, r0
    lbreq .kiw_if
    ldi64 r0, d_else
    cmp r9, r0
    lbreq .kiw_else
    ldi64 r0, d_then
    cmp r9, r0
    lbreq .kiw_then
    ldi64 r0, d_begin
    cmp r9, r0
    lbreq .kiw_begin
    ldi64 r0, d_until
    cmp r9, r0
    lbreq .kiw_until
    ldi64 r0, d_while
    cmp r9, r0
    lbreq .kiw_while
    ldi64 r0, d_repeat
    cmp r9, r0
    lbreq .kiw_repeat
    ldi64 r0, d_again
    cmp r9, r0
    lbreq .kiw_again
    ldi64 r0, d_do
    cmp r9, r0
    lbreq .kiw_do
    ldi64 r0, d_qdo
    cmp r9, r0
    lbreq .kiw_qdo
    ldi64 r0, d_loop
    cmp r9, r0
    lbreq .kiw_loop
    ldi64 r0, d_plus_loop
    cmp r9, r0
    lbreq .kiw_plus_loop
    ldi64 r0, d_leave
    cmp r9, r0
    lbreq .kiw_leave
    ldi64 r0, d_unloop
    cmp r9, r0
    lbreq .kiw_unloop
    ldi64 r0, d_exit
    cmp r9, r0
    lbreq .kiw_exit
    ldi64 r0, d_recurse
    cmp r9, r0
    lbreq .kiw_recurse
    ldi64 r0, d_to_r
    cmp r9, r0
    lbreq .kiw_to_r
    ldi64 r0, d_r_from
    cmp r9, r0
    lbreq .kiw_r_from
    ldi64 r0, d_r_fetch
    cmp r9, r0
    lbreq .kiw_r_fetch

    ; Any other IMMEDIATE word is forbidden inside a kernel
    mov r0, r1
    andi r0, 0x80
    lbrne krn_compile_reject

    ; Scan krn_vocab_table for admitted primitive
    ldi64 r13, krn_vocab_table
.kiw_scan:
    ldn r0, r13
    cmpi r0, 0
    breq .kiw_not_table
    cmp r0, r9
    breq .kiw_table_hit
    addi r13, 16
    br .kiw_scan
.kiw_table_hit:
    addi r13, 8
    ldn r1, r13                         ; R1 = _krn_* helper address
    ldi64 r11, krn_emit_call
    call.l r11
    ldi r0, 0
    ret.l

.kiw_not_table:
    ; Check if R9 is a previously compiled KERNEL: word
    subi r15, 8
    str r15, r9                         ; save dict entry
    ldi64 r11, entry_to_code
    call.l r11                          ; R9 = code address
    mov r10, r9
    mov r0, r9
    ldi64 r11, krn_is_kernel
    call.l r11
    ldn r9, r15                         ; restore dict entry
    addi r15, 8
    cmpi r0, 0
    breq .kiw_check_const
    ; Call target kernel entry at code + 11
    mov r1, r10
    addi r1, 11
    ldi64 r11, krn_emit_call
    call.l r11
    ldi r0, 0
    ret.l

.kiw_check_const:
    ; Check if R9 is a CONSTANT, VARIABLE, or CREATE address (compile-time literal)
    ldi64 r11, jit_push_value
    call.l r11
    cmpi r0, 0
    lbreq krn_compile_reject
    ldi64 r11, krn_compile_literal
    call.l r11
    ldi r0, 0
    ret.l

.kiw_run:
    ldi64 r11, entry_to_code
    call.l r11
    ldi r0, 1
    ret.l

; --- Kernel Control-Flow Emitters ---
.kiw_if:
    ldi64 r1, _krn_pop_r0
    ldi64 r11, krn_emit_call
    call.l r11
    ; cmpi r0, 0 = 66 00 00
    ldi r1, 0x66
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x00
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x00
    ldi64 r11, compile_byte
    call.l r11
    ; lbreq <fixup>
    ldi64 r11, var_here
    ldn r0, r11
    ldi r7, 3
    ldi64 r11, dict_preflight
    call.l r11
    ldi r7, 0x41
    st.b r0, r7
    inc r0
    subi r14, 8
    str r14, r0                         ; push fixup addr
    ldi r7, 0
    st.b r0, r7
    inc r0
    st.b r0, r7
    inc r0
    ldi64 r11, var_here
    str r11, r0
    ldi r0, 0
    ret.l

.kiw_else:
    ldi64 r11, w_else
    call.l r11
    ldi r0, 0
    ret.l

.kiw_then:
    ldi64 r11, w_then
    call.l r11
    ldi r0, 0
    ret.l

.kiw_begin:
    ldi64 r11, w_begin
    call.l r11
    ldi r0, 0
    ret.l

.kiw_until:
    ldi64 r1, _krn_pop_r0
    ldi64 r11, krn_emit_call
    call.l r11
    ldi r1, 0x66
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x00
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x00
    ldi64 r11, compile_byte
    call.l r11
    ldn r9, r14                         ; BEGIN target
    addi r14, 8
    ldi64 r11, var_here
    ldn r0, r11
    mov r1, r9
    sub r1, r0
    subi r1, 3
    ldi64 r11, check_branch16
    call.l r11
    ldi r7, 3
    ldi64 r11, dict_preflight
    call.l r11
    ldi r7, 0x41
    st.b r0, r7
    inc r0
    mov r7, r1
    lsri r7, 8
    st.b r0, r7
    inc r0
    st.b r0, r1
    inc r0
    ldi64 r11, var_here
    str r11, r0
    ldi r0, 0
    ret.l

.kiw_while:
    lbr .kiw_if

.kiw_repeat:
    ldi64 r11, w_repeat
    call.l r11
    ldi r0, 0
    ret.l

.kiw_again:
    ldi64 r11, w_again
    call.l r11
    ldi r0, 0
    ret.l

.kiw_do:
    ldi64 r1, _krn_do_enter
    ldi64 r11, krn_emit_call
    call.l r11
    ldi64 r11, var_here
    ldn r1, r11
    subi r14, 8
    str r14, r1                         ; push loop-target
    ldi64 r11, var_leave_base
    ldn r1, r11
    subi r14, 8
    str r14, r1                         ; push saved parent leave_base
    ldi64 r11, var_leave_count
    ldn r1, r11
    ldi64 r11, var_leave_base
    str r11, r1
    ldi r0, 0
    ret.l

.kiw_qdo:
    ldi64 r1, _krn_do_enter
    ldi64 r11, krn_emit_call
    call.l r11
    ; cmp r29, r30 = F3 77 DE
    ldi r1, 0xF3
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x77
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0xDE
    ldi64 r11, compile_byte
    call.l r11
    ; lbrne +16 = 42 00 10 (skips 13-byte call _krn_do_exit + 3-byte lbr)
    ldi r1, 0x42
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x00
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x10
    ldi64 r11, compile_byte
    call.l r11
    ; Zero-trip path: restore outer R29/R30 and jump to loop end
    ldi64 r1, _krn_do_exit
    ldi64 r11, krn_emit_call
    call.l r11
    ldi r1, 0x40
    ldi64 r11, compile_byte
    call.l r11
    ldi64 r11, var_here
    ldn r13, r11                        ; R13 = skip fixup addr
    ldi r1, 0x00
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x00
    ldi64 r11, compile_byte
    call.l r11
    ; Push loop-target = HERE
    ldi64 r11, var_here
    ldn r1, r11
    subi r14, 8
    str r14, r1
    ldi64 r11, var_leave_base
    ldn r1, r11
    subi r14, 8
    str r14, r1
    ldi64 r11, var_leave_count
    ldn r1, r11
    ldi64 r11, var_leave_base
    str r11, r1
    ldi r11, 128
    cmp r1, r11
    lbrcs krn_compile_reject
    mov r9, r1
    lsli r9, 3
    ldi64 r7, var_leave_fixups
    add r7, r9
    str r7, r13
    ldi64 r11, var_leave_count
    inc r1
    str r11, r1
    ldi r0, 0
    ret.l

.kiw_loop:
    ; inc r29 = F4 1D; cmp r29, r30 = F3 77 DE
    ldi r1, 0xF4
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x1D
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0xF3
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x77
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0xDE
    ldi64 r11, compile_byte
    call.l r11
    br .kiw_loop_tail

.kiw_plus_loop:
    ldi64 r1, _krn_pop_r0
    ldi64 r11, krn_emit_call
    call.l r11
    ; add r29, r0 = F2 70 D0; cmp r29, r30 = F3 77 DE
    ldi r1, 0xF2
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x70
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0xD0
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0xF3
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x77
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0xDE
    ldi64 r11, compile_byte
    call.l r11

.kiw_loop_tail:
    ; Pop saved parent leave_base -> R12, loop-target -> R9
    ldn r12, r14
    addi r14, 8
    ldn r9, r14
    addi r14, 8
    ; Emit lbrne <loop-target>
    ldi64 r11, var_here
    ldn r0, r11
    ldi r7, 3
    ldi64 r11, dict_preflight
    call.l r11
    ldi r7, 0x42                        ; LBRNE
    st.b r0, r7
    inc r0
    mov r1, r9
    sub r1, r0
    subi r1, 2
    ldi64 r11, check_branch16
    call.l r11
    mov r7, r1
    lsri r7, 8
    st.b r0, r7
    inc r0
    st.b r0, r1
    inc r0
    ldi64 r11, var_here
    str r11, r0
    ; Emit normal-exit restoration of outer R29/R30
    subi r15, 8
    str r15, r12
    ldi64 r1, _krn_do_exit
    ldi64 r11, krn_emit_call
    call.l r11
    ldn r12, r15
    addi r15, 8
    ; Resolve LEAVE / ?DO fixups to HERE (past _krn_do_exit)
    ldi64 r11, var_here
    ldn r0, r11
    ldi64 r11, var_leave_base
    ldn r7, r11
    ldi64 r11, var_leave_count
    ldn r1, r11
    ldi64 r9, var_leave_fixups
.kiw_leave_res:
    cmp r7, r1
    breq .kiw_leave_done
    mov r11, r7
    lsli r11, 3
    add r11, r9
    ldn r11, r11
    mov r13, r0
    sub r13, r11
    subi r13, 2
    mov r1, r13
    lsri r1, 8
    st.b r11, r1
    inc r11
    st.b r11, r13
    inc r7
    ldi64 r11, var_leave_count
    ldn r1, r11
    br .kiw_leave_res
.kiw_leave_done:
    ldi64 r11, var_leave_base
    ldn r1, r11
    ldi64 r11, var_leave_count
    str r11, r1
    ldi64 r11, var_leave_base
    str r11, r12
    ldi r0, 0
    ret.l

.kiw_leave:
    ldi64 r1, _krn_do_exit
    ldi64 r11, krn_emit_call
    call.l r11
    ldi r1, 0x40
    ldi64 r11, compile_byte
    call.l r11
    ldi64 r11, var_here
    ldn r13, r11
    ldi r1, 0x00
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x00
    ldi64 r11, compile_byte
    call.l r11
    ldi64 r11, var_leave_count
    ldn r1, r11
    ldi r11, 128
    cmp r1, r11
    lbrcs krn_compile_reject
    mov r9, r1
    lsli r9, 3
    ldi64 r7, var_leave_fixups
    add r7, r9
    str r7, r13
    inc r1
    ldi64 r11, var_leave_count
    str r11, r1
    ldi r0, 0
    ret.l

.kiw_unloop:
    ldi64 r1, _krn_do_exit
    ldi64 r11, krn_emit_call
    call.l r11
    ldi r0, 0
    ret.l

.kiw_exit:
    ldi64 r11, compile_ret
    call.l r11
    ldi r0, 0
    ret.l

.kiw_recurse:
    ldi64 r11, var_def_entry
    ldn r9, r11
    cmpi r9, 0
    lbreq krn_compile_reject
    ldi64 r11, entry_to_code
    call.l r11
    mov r1, r9
    addi r1, 11
    ldi64 r11, krn_emit_call
    call.l r11
    ldi r0, 0
    ret.l

.kiw_to_r:
    ldi64 r1, _krn_pop_r0
    ldi64 r11, krn_emit_call
    call.l r11
    ; subi r15, 8 (67 F0 08); str r15, r0 (54 F0)
    ldi r1, 0x67
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0xF0
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x08
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x54
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0xF0
    ldi64 r11, compile_byte
    call.l r11
    ldi r0, 0
    ret.l

.kiw_r_from:
    ; ldn r0, r15 (50 0F); addi r15, 8 (62 F0 08)
    ldi r1, 0x50
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x0F
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x62
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0xF0
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x08
    ldi64 r11, compile_byte
    call.l r11
    ldi64 r1, _krn_push_r0
    ldi64 r11, krn_emit_call
    call.l r11
    ldi r0, 0
    ret.l

.kiw_r_fetch:
    ; ldn r0, r15 (50 0F)
    ldi r1, 0x50
    ldi64 r11, compile_byte
    call.l r11
    ldi r1, 0x0F
    ldi64 r11, compile_byte
    call.l r11
    ldi64 r1, _krn_push_r0
    ldi64 r11, krn_emit_call
    call.l r11
    ldi r0, 0
    ret.l

; Admitted microcore kernel vocabulary table: [dict_entry : 8][helper : 8], 0-terminated.
krn_vocab_table:
    .dq d_dup,              _krn_dup
    .dq d_drop,             _krn_drop
    .dq d_swap,             _krn_swap
    .dq d_over,             _krn_over
    .dq d_rot,              _krn_rot
    .dq d_neg_rot,          _krn_neg_rot
    .dq d_nip,              _krn_nip
    .dq d_tuck,             _krn_tuck
    .dq d_qdup,             _krn_qdup
    .dq d_2dup,             _krn_2dup
    .dq d_2drop,            _krn_2drop
    .dq d_2swap,            _krn_2swap
    .dq d_2over,            _krn_2over
    .dq d_pick,             _krn_pick
    .dq d_depth,            _krn_depth
    .dq d_plus,             _krn_plus
    .dq d_minus,            _krn_minus
    .dq d_star,             _krn_star
    .dq d_slash,            _krn_slash
    .dq d_mod,              _krn_mod
    .dq d_slashmod,         _krn_slashmod
    .dq d_negate,           _krn_negate
    .dq d_abs,              _krn_abs
    .dq d_min,              _krn_min
    .dq d_max,              _krn_max
    .dq d_1plus,            _krn_1plus
    .dq d_1minus,           _krn_1minus
    .dq d_two_star,         _krn_2star
    .dq d_two_slash,        _krn_2slash
    .dq d_cell_plus,        _krn_cell_plus
    .dq d_cells,            _krn_cells
    .dq d_and,              _krn_and
    .dq d_or,               _krn_or
    .dq d_xor,              _krn_xor
    .dq d_invert,           _krn_invert
    .dq d_lshift,           _krn_lshift
    .dq d_rshift,           _krn_rshift
    .dq d_equal,            _krn_equal
    .dq d_not_equal,        _krn_not_equal
    .dq d_less,             _krn_less
    .dq d_greater,          _krn_greater
    .dq d_lte,              _krn_lte
    .dq d_gte,              _krn_gte
    .dq d_u_lt,             _krn_u_lt
    .dq d_u_gt,             _krn_u_gt
    .dq d_0eq,              _krn_0eq
    .dq d_zero_ne,          _krn_0ne
    .dq d_0lt,              _krn_0lt
    .dq d_zero_gt,          _krn_0gt
    .dq d_true,             _krn_true
    .dq d_false,            _krn_false
    .dq d_fetch,            _krn_fetch
    .dq d_store,            _krn_store
    .dq d_plus_store,       _krn_plus_store
    .dq d_cfetch,           _krn_cfetch
    .dq d_cstore,           _krn_cstore
    .dq d_wfetch,           _krn_wfetch
    .dq d_wstore,           _krn_wstore
    .dq d_lfetch,           _krn_lfetch
    .dq d_lstore,           _krn_lstore
    .dq d_spad,             _krn_spad
    .dq d_coreid,           _krn_coreid
    .dq d_ncores,           _krn_ncores
    .dq d_n_full,           _krn_n_full
    .dq d_micro_q,          _krn_micro_q
    .dq d_barrier_arrive,   _krn_barrier_arrive
    .dq d_barrier_status,   _krn_barrier_status
    .dq d_spin_fetch,       _krn_spin_fetch
    .dq d_spin_release,     _krn_spin_release
    .dq d_cl_priv_store,    _krn_cl_priv_store
    .dq d_cl_priv_fetch,    _krn_cl_priv_fetch
    .dq d_cl_mpu_base_store,  _krn_cl_mpu_base_store
    .dq d_cl_mpu_base_fetch,  _krn_cl_mpu_base_fetch
    .dq d_cl_mpu_limit_store, _krn_cl_mpu_limit_store
    .dq d_cl_mpu_limit_fetch, _krn_cl_mpu_limit_fetch
    .dq d_i,                _krn_i
    .dq d_j,                _krn_j
    .dq d_krn_crc_init,     _krn_crc_init
    .dq d_krn_crc_seed,     _krn_crc_seed
    .dq d_krn_crc_b,        _krn_crc_b
    .dq d_krn_crc_q,        _krn_crc_q
    .dq d_krn_crc_fin,      _krn_crc_fin
    .dq d_krn_crc_finraw,   _krn_crc_finraw
    .dq d_krn_sha256_init,  _krn_sha256_init
    .dq d_krn_sha256_block, _krn_sha256_block
    .dq d_krn_sha256_word,  _krn_sha256_word
    .dq d_krn_sha256_release, _krn_sha256_release
    .dq 0, 0

; =====================================================================
;  Multicore Forth Words
; =====================================================================

; COREID ( -- n )  push this core's hardware ID (0-15)
w_coreid:
    csrr r0, 0x20
    subi r14, 8
    str r14, r0
    ret.l

; NCORES ( -- n )  push number of hardware cores
w_ncores:
    csrr r0, 0x21
    subi r14, 8
    str r14, r0
    ret.l

; IPI-SEND ( xt core -- )  send XT to target core via IPI
;   Writes the 64-bit XT to mailbox DATA, then writes target core
;   to MBOX_SEND to trigger the IPI.
w_ipi_send:
    ldn r1, r14                         ; R1 = target core ID
    addi r14, 8
    ldn r0, r14                         ; R0 = XT (64-bit value)
    addi r14, 8
    ; Write XT to MBOX_DATA (8 bytes, little-endian)
    ldi64 r11, 0xFFFF_FF00_0000_0500    ; MBOX_DATA
    ldi r12, 0                          ; byte index
ipi_send_loop:
    mov r7, r0
    ldi r9, 0xFF
    and r7, r9                          ; low byte
    mov r9, r11
    add r9, r12
    st.b r9, r7                         ; write byte
    lsri r0, 8                          ; shift right 8
    addi r12, 1
    cmpi r12, 8
    lbrne ipi_send_loop
    ; Send IPI to target
    ldi64 r11, 0xFFFF_FF00_0000_0508    ; MBOX_SEND
    st.b r11, r1
    ret.l

; IPI-STATUS ( -- mask )  read pending IPI bitmask for this core
w_ipi_status:
    ldi64 r11, 0xFFFF_FF00_0000_0509    ; MBOX_STATUS
    ld.b r0, r11
    subi r14, 8
    str r14, r0
    ret.l

; IPI-PENDING ( -- mask )  every sender whose signal is pending for this core
;   CSR MBOX's whole 64-bit mask: bit n is set while the participant with
;   ID n has signalled this core, the cores and, above them, the chiplet
;   ports.  IPI-STATUS reads the 8-bit MBOX_STATUS, which shows IDs 0 to 7,
;   so it misses a port whose ID lies above them, as every port's does on
;   the standard die, whose sixteen cores take IDs 0 to 15.  The CSR path
;   serves the full cores.
w_ipi_pending:
    csrr r0, 0x22
    subi r14, 8
    str r14, r0
    ret.l

; IPI-ACK ( core -- )  acknowledge IPI from given core
w_ipi_ack:
    ldn r0, r14
    addi r14, 8
    ldi64 r11, 0xFFFF_FF00_0000_050A    ; MBOX_ACK
    st.b r11, r0
    ret.l

; MBOX! ( d -- )  write 64-bit value to mailbox outgoing data
w_mbox_store:
    ldn r0, r14                         ; R0 = 64-bit value
    addi r14, 8
    ldi64 r11, 0xFFFF_FF00_0000_0500    ; MBOX_DATA
    ldi r12, 0
mbox_store_loop:
    mov r7, r0
    ldi r9, 0xFF
    and r7, r9
    mov r9, r11
    add r9, r12
    st.b r9, r7
    lsri r0, 8
    addi r12, 1
    cmpi r12, 8
    lbrne mbox_store_loop
    ret.l

; MBOX@ ( -- d )  read 64-bit value from mailbox incoming data
w_mbox_fetch:
    ldi64 r11, 0xFFFF_FF00_0000_0500    ; MBOX_DATA
    ldi r0, 0                           ; accumulator
    ldi r12, 0
mbox_fetch_loop:
    mov r1, r11
    add r1, r12
    ld.b r1, r1
    mov r7, r12
    ldi r9, 3
    shl r7, r9                          ; byte_index * 8
    shl r1, r7
    or r0, r1
    addi r12, 1
    cmpi r12, 8
    lbrne mbox_fetch_loop
    subi r14, 8
    str r14, r0
    ret.l

; SPIN@ ( n -- flag )  try to acquire spinlock n; flag = 0 if acquired
w_spin_fetch:
    ldn r0, r14                         ; R0 = lock number
    ; Address = SPIN_BASE + n * 4
    ldi r1, 2
    shl r0, r1                          ; n * 4
    ldi64 r11, 0xFFFF_FF00_0000_0600    ; SPIN_BASE
    add r11, r0
    ld.b r0, r11                        ; read ACQUIRE: 0=got it, 1=busy
    str r14, r0                         ; replace TOS with result
    ret.l

; SPIN! ( n -- )  release spinlock n
w_spin_release:
    ldn r0, r14                         ; R0 = lock number
    addi r14, 8                         ; drop
    ; Address = SPIN_BASE + n * 4 + 1
    ldi r1, 2
    shl r0, r1                          ; n * 4
    ldi64 r11, 0xFFFF_FF00_0000_0600    ; SPIN_BASE
    add r11, r0
    addi r11, 1                         ; +1 for RELEASE register
    ldi r0, 1
    st.b r11, r0                        ; write anything to release
    ret.l

; WAKE-CORE ( xt core -- )  convenience: send XT via IPI to wake a core
;   Pre-writes the XT into worker_xt_table[core] so CORE-STATUS sees
;   non-zero immediately, then sends the IPI.  The handler will
;   overwrite the slot with the same value — harmless.
w_wake_core:
    ; Pre-write XT into worker_xt_table[core] (shared memory)
    ; Stack: ( xt core -- )  → TOS = core, NOS = xt
    ldn r0, r14                         ; R0 = core ID (TOS)
    ldi r1, 3
    shl r0, r1                          ; core_id * 8
    ldi64 r11, worker_xt_table
    add r11, r0                         ; R11 → worker_xt[core]
    addi r14, 8                         ; peek at NOS (xt)
    ldn r0, r14                         ; R0 = xt
    str r11, r0                         ; worker_xt[core] = xt
    subi r14, 8                         ; restore stack pointer
    ; Now delegate to IPI-SEND (stack still: xt core)
    ldi64 r11, w_ipi_send
    call.l r11
    ret.l

; =====================================================================
;  Performance Counter Words
; =====================================================================

; PERF-CYCLES ( -- n )  push cycle counter
w_perf_cycles:
    csrr r0, 0x68
    subi r14, 8
    str r14, r0
    ret.l

; PERF-STALLS ( -- n )  push stall counter
w_perf_stalls:
    csrr r0, 0x69
    subi r14, 8
    str r14, r0
    ret.l

; PERF-TILEOPS ( -- n )  push tile-op counter
w_perf_tileops:
    csrr r0, 0x6A
    subi r14, 8
    str r14, r0
    ret.l

; PERF-EXTMEM ( -- n )  push external-memory beat counter
w_perf_extmem:
    csrr r0, 0x6B
    subi r14, 8
    str r14, r0
    ret.l

; PERF-RESET ( -- )  reset all perf counters and re-enable
w_perf_reset:
    ldi r0, 3
    csrw 0x6C, r0
    ret.l

; =====================================================================
;  CRC Engine — checked ISA transactions (EXT.CRYPTO FB 00-06)
; =====================================================================
; CRC is private on a full core and owner-arbitrated within a microcluster.
; BIOS additionally tracks the complete (COREID,TASK-ID) caller in one
; topology-sized record per global core.  Every record check and CRC
; instruction executes with the caller's exact interrupt state saved.
;
;   CRC.INIT          — reset accumulator to all-ones (mode-dependent)
;   CRC.B   Rd, Rs    — feed 1 byte from Rs[7:0], result → Rd
;   CRC.Q   Rd, Rs    — feed 8 bytes from Rs (LE order), result → Rd
;   CRC.FIN Rd, Rs    — finalize atomically, result → CRC_ACC and Rd
;   CRC.MODE imm8     — select one complete mode
;   CRC.SEED Rd, Rs   — load a mode-width accumulator from Rs
;   CRC.FINRAW Rd,Rs — publish raw accumulator and release atomically

; CRYPTO-CAPS@ ( -- caps )  raw System Info capability discovery.
w_crypto_caps_fetch:
    ldi64 r11, 0xFFFF_FF00_0000_0360  ; SysInfo CRYPTO_CAPS
    ldn r0, r11
    subi r14, 8
    str r14, r0
    ret.l

; Resolve the calling context's topology-sized record.
; Returns R0=0 and R10=record, R7=COREID, R12=TASK-ID, or R0=2 without
; touching the table when COREID is outside advertised NUM_CORES.
; Call only inside a saved-IE critical section.
_crc_current_record:
    csrr r7, 0x20                       ; full global COREID
    ldi64 r11, 0xFFFF_FF00_0000_0310  ; SysInfo NUM_CORES
    ldn r0, r11
    cmp r7, r0
    lbrcs .crc_current_record_bad      ; COREID >= NUM_CORES

    mov r10, r7
    lsli r10, 4                        ; one 16-byte record per core
    ldi64 r11, var_crc_owner_base
    ldn r11, r11
    add r10, r11

    ldi r12, 0                         ; worker/full secondary task identity
    cmpi r7, 0
    brne .crc_current_record_ok
    ldi64 r11, var_task_active
    ldn r12, r11                       ; core-0 cooperative task identity
.crc_current_record_ok:
    ldi r0, 0
    ret.l
.crc_current_record_bad:
    ldi r0, 2
    ret.l

; Require the current record to contain the exact full caller identity.
; Returns R0=0 or STATE/OWNER (2), preserving R10/R7/R12 on success.
_crc_require_owner:
    ldi64 r11, _crc_current_record
    call.l r11
    cmpi r0, 0
    brne .crc_require_owner_done
    ldn r11, r10
    cmp r11, r7
    brne .crc_require_owner_bad
    mov r11, r10
    addi r11, 8
    ldn r11, r11
    cmp r11, r12
    breq .crc_require_owner_done
.crc_require_owner_bad:
    ldi r0, 2
.crc_require_owner_done:
    ret.l

; Unpublish owner-core first, then clear the no-longer-visible task field.
; R10 remains the record address; R0 and R13 are preserved.
_crc_clear_owner:
    ldi64 r11, 0xFFFF_FFFF_FFFF_FFFF
    str r10, r11
    mov r11, r10
    addi r11, 8
    ldi r1, 0
    str r11, r1
    ret.l

_crc_push_status:
    subi r14, 8
    str r14, r0
    ret.l

; Return R13 as the value followed by R0 as top-of-stack status.
_crc_push_value_status:
    subi r14, 8
    str r14, r13
    subi r14, 8
    str r14, r0
    ret.l

; CRC-MODE! ( mode -- status )
; Ordered validation: recognize complete mode, require reflected/raw
; capability for 4/5/6, then check this core's software owner record.
w_crc_mode_store:
    ldn r13, r14
    addi r14, 8
    cmpi r13, 0
    lbreq .crc_mode_valid
    cmpi r13, 1
    lbreq .crc_mode_valid
    cmpi r13, 2
    lbreq .crc_mode_valid
    cmpi r13, 4
    lbreq .crc_mode_reflected
    cmpi r13, 5
    lbreq .crc_mode_reflected
    cmpi r13, 6
    lbreq .crc_mode_reflected
    ldi r0, 3                         ; RANGE: not one of the six modes
    lbr .crc_mode_return

.crc_mode_reflected:
    ldi64 r11, 0xFFFF_FF00_0000_0360
    ldn r0, r11
    andi r0, 0x01                    ; CRC_REFLECT_RAW
    cmpi r0, 0
    lbrne .crc_mode_valid
    ldi r0, 1                         ; UNSUPPORTED
    lbr .crc_mode_return

.crc_mode_valid:
    csrr r0, 0x09
    subi r15, 8
    str r15, r0                       ; exact prior IE
    di

    ldi64 r11, _crc_current_record
    call.l r11
    cmpi r0, 0
    lbrne .crc_mode_restore
    ldn r11, r10
    ldi64 r1, 0xFFFF_FFFF_FFFF_FFFF
    cmp r11, r1
    lbrne .crc_mode_owned

    cmpi r13, 0
    lbreq .crc_mode_issue_0
    cmpi r13, 1
    lbreq .crc_mode_issue_1
    cmpi r13, 2
    lbreq .crc_mode_issue_2
    cmpi r13, 4
    lbreq .crc_mode_issue_4
    cmpi r13, 5
    lbreq .crc_mode_issue_5
    crc.mode 6
    lbr .crc_mode_publish
.crc_mode_issue_0:
    crc.mode 0
    lbr .crc_mode_publish
.crc_mode_issue_1:
    crc.mode 1
    lbr .crc_mode_publish
.crc_mode_issue_2:
    crc.mode 2
    lbr .crc_mode_publish
.crc_mode_issue_4:
    crc.mode 4
    lbr .crc_mode_publish
.crc_mode_issue_5:
    crc.mode 5

.crc_mode_publish:
    mov r11, r10
    addi r11, 8
    str r11, r12                      ; task first
    str r10, r7                       ; publish core last
    ldi r0, 0
    lbr .crc_mode_restore
.crc_mode_owned:
    ldi r0, 2                         ; STATE/OWNER
.crc_mode_restore:
    ldn r1, r15
    addi r15, 8
    csrw 0x09, r1
.crc_mode_return:
    ldi64 r11, _crc_push_status
    call.l r11
    ret.l

; CRC-RESET ( -- status )  load the selected mode's all-ones initial value.
w_crc_reset:
    csrr r0, 0x09
    subi r15, 8
    str r15, r0
    di
    ldi64 r11, _crc_require_owner
    call.l r11
    cmpi r0, 0
    brne .crc_reset_restore
    crc.init
    ldi r0, 0
.crc_reset_restore:
    ldn r1, r15
    addi r15, 8
    csrw 0x09, r1
    ldi64 r11, _crc_push_status
    call.l r11
    ret.l

; CRC-INIT! ( seed -- status )  load a mode-width arbitrary seed.
w_crc_init_store:
    ldn r13, r14
    addi r14, 8
    csrr r0, 0x09
    subi r15, 8
    str r15, r0
    di
    ldi64 r11, _crc_require_owner
    call.l r11
    cmpi r0, 0
    brne .crc_init_restore
    crc.seed r13, r13
    ldi r0, 0
.crc_init_restore:
    ldn r1, r15
    addi r15, 8
    csrw 0x09, r1
    ldi64 r11, _crc_push_status
    call.l r11
    ret.l

; CRC-FEED ( cell -- status )  feed eight bytes least-significant first.
w_crc_feed:
    ldn r13, r14
    addi r14, 8
    csrr r0, 0x09
    subi r15, 8
    str r15, r0
    di
    ldi64 r11, _crc_require_owner
    call.l r11
    cmpi r0, 0
    brne .crc_feed_restore
    crc.q r13, r13
    ldi r0, 0
.crc_feed_restore:
    ldn r1, r15
    addi r15, 8
    csrw 0x09, r1
    ldi64 r11, _crc_push_status
    call.l r11
    ret.l

; CRC-FEED-BYTE ( byte -- status )  feed exactly the low byte.
w_crc_feed_byte:
    ldn r13, r14
    addi r14, 8
    csrr r0, 0x09
    subi r15, 8
    str r15, r0
    di
    ldi64 r11, _crc_require_owner
    call.l r11
    cmpi r0, 0
    brne .crc_feed_byte_restore
    crc.b r13, r13
    ldi r0, 0
.crc_feed_byte_restore:
    ldn r1, r15
    addi r15, 8
    csrw 0x09, r1
    ldi64 r11, _crc_push_status
    call.l r11
    ret.l

; CRC@ ( -- raw status )  owner-checked running accumulator read.
w_crc_fetch:
    ldi r13, 0
    csrr r0, 0x09
    subi r15, 8
    str r15, r0
    di
    ldi64 r11, _crc_require_owner
    call.l r11
    cmpi r0, 0
    brne .crc_fetch_restore
    csrr r0, 0x80                     ; CSR_CRC_ACC
    mov r13, r0
    ldi r0, 0
.crc_fetch_restore:
    ldn r1, r15
    addi r15, 8
    csrw 0x09, r1
    ldi64 r11, _crc_push_value_status
    call.l r11
    ret.l

; CRC-RAW-FINAL@ ( -- raw status )
; A missing capability returns 0 1.  An exact owner of an already-open
; non-reflected transaction is ordinarily finalized only to release it.
w_crc_raw_final_fetch:
    ldi r13, 0
    ldi64 r11, 0xFFFF_FF00_0000_0360
    ldn r0, r11
    andi r0, 0x01
    cmpi r0, 0
    lbreq .crc_raw_unsupported

    csrr r0, 0x09
    subi r15, 8
    str r15, r0
    di
    ldi64 r11, _crc_require_owner
    call.l r11
    cmpi r0, 0
    brne .crc_raw_restore
    crc.finraw r13, r0
    ldi64 r11, _crc_clear_owner
    call.l r11
    ldi r0, 0
.crc_raw_restore:
    ldn r1, r15
    addi r15, 8
    csrw 0x09, r1
    ldi64 r11, _crc_push_value_status
    call.l r11
    ret.l

.crc_raw_unsupported:
    csrr r0, 0x09
    subi r15, 8
    str r15, r0
    di
    ldi64 r11, _crc_require_owner
    call.l r11
    cmpi r0, 0
    brne .crc_raw_unsupported_done
    csrr r0, 0x81                     ; only modes 0/1/2 get release cleanup
    cmpi r0, 0
    breq .crc_raw_unsupported_release
    cmpi r0, 1
    breq .crc_raw_unsupported_release
    cmpi r0, 2
    brne .crc_raw_unsupported_done
.crc_raw_unsupported_release:
    crc.fin r11, r0                   ; discard finalized value
    ldi64 r11, _crc_clear_owner
    call.l r11
.crc_raw_unsupported_done:
    ldi r0, 1                         ; capability result has priority
    ldn r1, r15
    addi r15, 8
    csrw 0x09, r1
    ldi64 r11, _crc_push_value_status
    call.l r11
    ret.l

; CRC-FINAL@ ( -- finalized )  result-only checked finalization.
; Misuse returns zero and does not issue a CRC instruction.
w_crc_final_fetch:
    ldi r13, 0
    csrr r0, 0x09
    subi r15, 8
    str r15, r0
    di
    ldi64 r11, _crc_require_owner
    call.l r11
    cmpi r0, 0
    brne .crc_final_restore
    crc.fin r13, r0
    ldi64 r11, _crc_clear_owner
    call.l r11
.crc_final_restore:
    ldn r1, r15
    addi r15, 8
    csrw 0x09, r1
    subi r14, 8
    str r14, r13
    ret.l

; =====================================================================
;  AES-256/128 Engine, GCM and CBC — MMIO at 0xFFFF_FF00_0000_0700
; =====================================================================
; AES base   = 0xFFFF_FF00_0000_0700
;   KEY    +0x00 (W)  256-bit key (32 bytes LE)
;   IV     +0x20 (W)  GCM's 96-bit IV/nonce (12 bytes), or CBC's 16 bytes
;   AAD-LEN+0x30 (W)  AAD length in bytes (32-bit LE); 0 for CBC
;   DAT-LEN+0x34 (W)  Data length in bytes (32-bit LE); whole blocks for CBC
;   CMD    +0x38 (W)  0=encrypt, 1=decrypt
;   STATUS +0x39 (R)  0=idle, 1=busy, 2=done, 3=auth-fail
;   KEYMODE+0x3A (RW) 0=AES-256, 1=AES-128
;   MODE   +0x3B (RW) 0=GCM, 1=CBC
;   DIN    +0x40 (W)  128-bit data input (16 bytes LE)
;   DOUT   +0x50 (R)  128-bit data output (16 bytes LE)
;   TAG    +0x60 (R/W) 128-bit GCM authentication tag

; AES-KEY! ( addr -- )  Write 32-byte key from memory address.
;   Writes all 32 bytes byte-by-byte to AES_KEY register.
w_aes_key_store:
    ldn r9, r14             ; r9 = source address
    addi r14, 8
    ldi64 r7, 0xFFFF_FF00_0000_0700    ; AES_KEY base
    ldi r12, 0              ; byte counter
.aes_key_loop:
    mov r13, r9
    add r13, r12            ; src + offset
    ld.b r0, r13            ; load one byte from RAM
    mov r11, r7
    add r11, r12            ; dst + offset
    st.b r11, r0            ; store to MMIO
    addi r12, 1
    cmpi r12, 32
    brcc .aes_key_loop
    ret.l

; AES-IV! ( addr -- )  Write 12-byte IV from memory address.
w_aes_iv_store:
    ldn r9, r14
    addi r14, 8
    ldi64 r7, 0xFFFF_FF00_0000_0720    ; AES_IV base
    ldi r12, 0
.aes_iv_loop:
    mov r13, r9
    add r13, r12
    ld.b r0, r13
    mov r11, r7
    add r11, r12
    st.b r11, r0
    addi r12, 1
    cmpi r12, 12
    brcc .aes_iv_loop
    ret.l

; AES-CBC-IV! ( addr -- )  Write CBC's 16-byte IV from memory address.
w_aes_cbc_iv_store:
    ldn r9, r14
    addi r14, 8
    ldi64 r7, 0xFFFF_FF00_0000_0720    ; AES_IV base
    ldi r12, 0
.aes_cbc_iv_loop:
    mov r13, r9
    add r13, r12
    ld.b r0, r13
    mov r11, r7
    add r11, r12
    st.b r11, r0
    addi r12, 1
    cmpi r12, 16
    brcc .aes_cbc_iv_loop
    ret.l

; AES-AAD-LEN! ( n -- )  Set AAD length (32-bit).
w_aes_aad_len_store:
    ldn r0, r14
    addi r14, 8
    ldi64 r11, 0xFFFF_FF00_0000_0730   ; AES_AAD_LEN
    st.w r11, r0
    ret.l

; AES-DATA-LEN! ( n -- )  Set data length (32-bit).
w_aes_data_len_store:
    ldn r0, r14
    addi r14, 8
    ldi64 r11, 0xFFFF_FF00_0000_0734   ; AES_DATA_LEN
    st.w r11, r0
    ret.l

; AES-CMD! ( n -- )  Write command byte: 0=encrypt, 1=decrypt.
w_aes_cmd_store:
    ldn r0, r14
    addi r14, 8
    ldi64 r11, 0xFFFF_FF00_0000_0738   ; AES_CMD
    st.b r11, r0
    ret.l

; AES-STATUS@ ( -- n )  Read AES status byte.
w_aes_status_fetch:
    ldi64 r11, 0xFFFF_FF00_0000_0739   ; AES_STATUS
    ld.b r0, r11
    subi r14, 8
    str r14, r0
    ret.l

; AES-KEY-MODE! ( n -- )  Set key mode: 0=AES-256, 1=AES-128.
w_aes_key_mode_store:
    ldn r0, r14
    addi r14, 8
    ldi64 r11, 0xFFFF_FF00_0000_073A   ; AES_KEY_MODE
    st.b r11, r0
    ret.l

; AES-MODE! ( n -- )  Select the block mode: 0=GCM, 1=CBC.
w_aes_mode_store:
    ldn r0, r14
    addi r14, 8
    ldi64 r11, 0xFFFF_FF00_0000_073B   ; AES_MODE
    st.b r11, r0
    ret.l

; AES-DIN! ( addr -- )  Write 16-byte block from memory to AES_DIN.
w_aes_din_store:
    ldn r9, r14
    addi r14, 8
    ldi64 r7, 0xFFFF_FF00_0000_0740   ; AES_DIN base
    ldi r12, 0
.aes_din_loop:
    mov r13, r9
    add r13, r12
    ld.b r0, r13
    mov r11, r7
    add r11, r12
    st.b r11, r0
    addi r12, 1
    cmpi r12, 16
    brcc .aes_din_loop
    ret.l

; AES-DOUT@ ( addr -- )  Read 16-byte block from AES_DOUT to memory.
w_aes_dout_fetch:
    ldn r9, r14
    addi r14, 8
    ldi64 r7, 0xFFFF_FF00_0000_0750   ; AES_DOUT base
    ldi r12, 0
.aes_dout_loop:
    mov r11, r7
    add r11, r12
    ld.b r0, r11
    mov r13, r9
    add r13, r12
    st.b r13, r0
    addi r12, 1
    cmpi r12, 16
    brcc .aes_dout_loop
    ret.l

; AES-TAG@ ( addr -- )  Read 16-byte tag from AES_TAG to memory.
w_aes_tag_fetch:
    ldn r9, r14
    addi r14, 8
    ldi64 r7, 0xFFFF_FF00_0000_0760   ; AES_TAG base
    ldi r12, 0
.aes_tag_loop:
    mov r11, r7
    add r11, r12
    ld.b r0, r11
    mov r13, r9
    add r13, r12
    st.b r13, r0
    addi r12, 1
    cmpi r12, 16
    brcc .aes_tag_loop
    ret.l

; AES-TAG! ( addr -- )  Write 16-byte expected tag to AES_TAG.
w_aes_tag_store:
    ldn r9, r14
    addi r14, 8
    ldi64 r7, 0xFFFF_FF00_0000_0760   ; AES_TAG base
    ldi r12, 0
.aes_tag_store_loop:
    mov r13, r9
    add r13, r12
    ld.b r0, r13
    mov r11, r7
    add r11, r12
    st.b r11, r0
    addi r12, 1
    cmpi r12, 16
    brcc .aes_tag_store_loop
    ret.l

; =====================================================================
;  Checked SHA-3 / SHAKE / raw Keccak-f[1600]
; =====================================================================
; SHA3 base = 0xFFFF_FF00_0000_0780, exact size 96 bytes.
;   CMD         +0x00 (W byte)  1 INIT, 3 FINAL, 4 NEXT, 6 F1600, 7 CLEAR
;   STATUS      +0x01 (R byte)  phase[1:0] | owner[3:2]
;   CTRL        +0x02 (RW byte) mode 0..3
;   ERROR       +0x03 (R byte)
;   DIN         +0x08 (W byte)
;   DOUT        +0x10..+0x4F (R byte/qword), one stable 64-byte window
;   STATE_INDEX +0x50 (RW byte), lane 0..24
;   STATE_DATA  +0x58..+0x5F (RW byte/qword), selected little-endian lane
;
; Checked words use the shared status namespace:
;   0 OK, 1 UNSUPPORTED, 2 STATE/OWNER, 3 RANGE, 4 PROTECTED,
;   5 TIMEOUT, 6 HARDWARE/PROTOCOL.
; Hardware spinlock 8 plus full-width owner fields serialize the complete
; transaction.  Fixed hashes and one-shot raw permutations publish only after
; command 7 proves the engine quiescent.  SHAKE retains the guard until CLEAR.

; Resolve the full current {COREID,TASK-ID}.  Returns R0=0 or STATE/OWNER.
_crypto_current_identity:
    csrr r7, 0x20
    ldi64 r11, 0xFFFF_FF00_0000_0310  ; SysInfo NUM_CORES
    ldn r0, r11
    cmp r7, r0
    lbrcs .crypto_identity_bad
    ldi r12, 0
    cmpi r7, 0
    brne .crypto_identity_ok
    ldi64 r11, var_task_active
    ldn r12, r11
.crypto_identity_ok:
    ldi r0, 0
    ret.l
.crypto_identity_bad:
    ldi r0, 2
    ret.l

; Acquire lock 8 and publish the exact software owner.  A same-core
; re-entrant hardware acquire observes the already-published owner and must
; not release the outer transaction.
_crypto_guard_acquire:
    csrr r0, 0x09
    subi r15, 8
    str r15, r0
    di
    ldi64 r11, _crypto_current_identity
    call.l r11
    cmpi r0, 0
    brne .crypto_acquire_restore
    ldi64 r11, 0xFFFF_FF00_0000_0620  ; spinlock 8 acquire
    ld.b r0, r11
    cmpi r0, 0
    brne .crypto_acquire_busy
    ldi64 r11, var_crypto_owner_core
    ldn r1, r11
    ldi64 r0, 0xFFFF_FFFF_FFFF_FFFF
    cmp r1, r0
    brne .crypto_acquire_busy          ; re-entry: retain outer lock
    ldi64 r11, var_crypto_owner_task
    str r11, r12                       ; task first
    ldi64 r11, var_crypto_owner_core
    str r11, r7                        ; publish core last
    ldi r0, 0
    br .crypto_acquire_restore
.crypto_acquire_busy:
    ldi r0, 2
.crypto_acquire_restore:
    ldn r1, r15
    addi r15, 8
    csrw 0x09, r1
    ret.l

; Require the exact retained owner without touching the device on failure.
_crypto_require_owner:
    ldi64 r11, _crypto_current_identity
    call.l r11
    cmpi r0, 0
    brne .crypto_require_done
    ldi64 r11, var_crypto_owner_core
    ldn r1, r11
    cmp r1, r7
    brne .crypto_require_bad
    ldi64 r11, var_crypto_owner_task
    ldn r1, r11
    cmp r1, r12
    breq .crypto_require_done
.crypto_require_bad:
    ldi r0, 2
.crypto_require_done:
    ret.l

; Unpublish then release lock 8 in one saved-IE critical section.
_crypto_guard_release:
    csrr r0, 0x09
    subi r15, 8
    str r15, r0
    di
    ldi64 r11, var_crypto_owner_core
    ldi64 r1, 0xFFFF_FFFF_FFFF_FFFF
    str r11, r1
    ldi r1, 0
    ldi64 r11, var_crypto_owner_task
    str r11, r1
    ldi64 r11, 0xFFFF_FF00_0000_0621  ; spinlock 8 release
    st.b r11, r1
    ldn r1, r15
    addi r15, 8
    csrw 0x09, r1
    ret.l

_crypto_wipe_scratch:
    ldi64 r11, crypto_scratch
    ldi r12, 25
    ldi r1, 0
.crypto_wipe_scratch_loop:
    str r11, r1
    addi r11, 8
    dec r12
    cmpi r12, 0
    brne .crypto_wipe_scratch_loop
    ret.l

_crypto_reset_logical:
    ldi r1, 0
    ldi64 r11, var_crypto_owner_kind
    str r11, r1
    ldi64 r11, var_crypto_mode
    str r11, r1
    ldi64 r11, var_crypto_phase
    str r11, r1
    ldi64 r11, var_crypto_window_offset
    str r11, r1
    ret.l

; Finish a proved-quiescent transaction.  Caller publication, when any,
; occurs before this helper so the guard remains owned for the whole copy.
_crypto_finish_release:
    ldi64 r11, _crypto_wipe_scratch
    call.l r11
    ldi64 r11, _crypto_reset_logical
    call.l r11
    ldi64 r11, _crypto_guard_release
    call.l r11
    ret.l

; Convert the generic caller-span helper to the common crypto statuses.
; Input R9=address, R10=length; returns 0, 3, or 4.
_crypto_span_status:
    ldi64 r11, _caller_span_status
    call.l r11
    cmpi r0, 2
    brne .crypto_span_maybe_protected
    ldi r0, 3
    ret.l
.crypto_span_maybe_protected:
    cmpi r0, 3
    brne .crypto_span_done
    ldi r0, 4
.crypto_span_done:
    ret.l

; Execute one checked SHA3/Keccak/WOTS byte transaction.  R7 is the MMIO
; address.
; Reads return R1=data and R0=status; writes take R1=data and return R0=status.
; The zero status is installed before the potentially faulting instruction so
; normal completion falls directly through the saved-PC recovery label.
_sha3_mmio_read8:
    ldi r0, 0
    ld.b r1, r7
.sha3_mmio_read8_return:
    ret.l

_sha3_mmio_write8:
    ldi r0, 0
    st.b r7, r1
.sha3_mmio_write8_return:
    ret.l

; Map a terminal device ERROR phase to a checked status.  ERROR=2 is the
; only owner/state classification; every other code is hardware/protocol.
_sha3_map_error:
    ldi64 r7, 0xFFFF_FF00_0000_0783
    ldi64 r11, _sha3_mmio_read8
    call.l r11
    cmpi r0, 0
    brne .sha3_map_done
    mov r0, r1
    cmpi r0, 2
    brne .sha3_map_hardware
    ldi r0, 2
    ret.l
.sha3_map_hardware:
    ldi r0, 6
.sha3_map_done:
    ret.l

; Bounded normal completion wait.  R13=expected DONE/IDLE status and
; R12=the one legal BUSY status.  Terminal data on poll 64 wins.
_sha3_wait_status:
    ldi r10, 64
    ldi64 r7, 0xFFFF_FF00_0000_0781
.sha3_wait_status_loop:
    ldi64 r11, _sha3_mmio_read8
    call.l r11
    cmpi r0, 0
    brne .sha3_wait_done
    mov r0, r1
    cmp r0, r13
    breq .sha3_wait_ok
    cmp r0, r12
    brne .sha3_wait_terminal
    dec r10
    cmpi r10, 0
    brne .sha3_wait_status_loop
    ldi r0, 5
    ret.l
.sha3_wait_terminal:
    cmpi r0, 0x03
    breq .sha3_wait_error
    cmpi r0, 0x07
    breq .sha3_wait_error
    cmpi r0, 0x0B
    breq .sha3_wait_error
    ldi r0, 6
    ret.l
.sha3_wait_error:
    ldi64 r11, _sha3_map_error
    call.l r11
    ret.l
.sha3_wait_ok:
    ldi r0, 0
.sha3_wait_done:
    ret.l

; Command 7 wait.  A terminal zero on poll 128 wins; sponge/raw BUSY are the
; only nonterminal states.  Failure retains the software and hardware guard.
_sha3_clear_hardware:
    ldi64 r7, 0xFFFF_FF00_0000_0780
    ldi r1, 7
    ldi64 r11, _sha3_mmio_write8
    call.l r11
    cmpi r0, 0
    brne .sha3_clear_hardware_done
    ldi r10, 128
    inc r7                               ; STATUS
.sha3_clear_wait_loop:
    ldi64 r11, _sha3_mmio_read8
    call.l r11
    cmpi r0, 0
    brne .sha3_clear_hardware_done
    mov r0, r1
    cmpi r0, 0
    breq .sha3_clear_ok
    cmpi r0, 0x05
    breq .sha3_clear_busy
    cmpi r0, 0x09
    breq .sha3_clear_busy
    cmpi r0, 0x03
    breq .sha3_clear_error
    cmpi r0, 0x07
    breq .sha3_clear_error
    cmpi r0, 0x0B
    breq .sha3_clear_error
    ldi r0, 6
    ret.l
.sha3_clear_busy:
    dec r10
    cmpi r10, 0
    brne .sha3_clear_wait_loop
    ldi r0, 5
    ret.l
.sha3_clear_error:
    ldi64 r11, _sha3_map_error
    call.l r11
    ret.l
.sha3_clear_ok:
    ldi r0, 0
.sha3_clear_hardware_done:
    ret.l

; R13 is the first failure.  A successful cleanup returns that failure;
; failed quiescence returns its own status and retains the guard fail-closed.
_sha3_fail_cleanup:
    subi r15, 8
    str r15, r13
    ldi64 r11, _sha3_clear_hardware
    call.l r11
    cmpi r0, 0
    brne .sha3_fail_clear_failed
    ldi64 r11, _crypto_finish_release
    call.l r11
    ldn r0, r15
    ldi r1, 0
    str r15, r1
    addi r15, 8
    ret.l
.sha3_fail_clear_failed:
    ldi64 r11, _crypto_wipe_scratch
    call.l r11
    ldi r1, 0
    str r15, r1
    addi r15, 8
    ret.l

; SHA3-BEGIN ( mode -- status )
w_sha3_begin:
    ldn r13, r14
    addi r14, 8
    ldi64 r11, 0xFFFF_FF00_0000_0360
    ldn r0, r11
    andi r0, 0x02                      ; SHA3_STREAM
    cmpi r0, 0
    lbreq .sha3_begin_unsupported
    cmpi r13, 0
    lbrmi .sha3_begin_range
    cmpi r13, 4
    lbrcs .sha3_begin_range
    ldi64 r11, _crypto_guard_acquire
    call.l r11
    cmpi r0, 0
    lbrne .sha3_begin_return
    ldi64 r11, var_crypto_owner_kind
    ldi r1, 1                          ; sponge
    str r11, r1

_sha3_begin_status_address:
    ldi64 r7, 0xFFFF_FF00_0000_0781
    ldi64 r11, _sha3_mmio_read8
    call.l r11
    cmpi r0, 0
    lbrne .sha3_begin_mmio_fail
    cmpi r1, 0
    lbrne .sha3_begin_protocol
    inc r7                             ; CTRL
    mov r1, r13
    ldi64 r11, _sha3_mmio_write8
    call.l r11
    cmpi r0, 0
    lbrne .sha3_begin_mmio_fail
    subi r7, 2                         ; CMD
    ldi r1, 1
    ldi64 r11, _sha3_mmio_write8
    call.l r11
    cmpi r0, 0
    lbrne .sha3_begin_mmio_fail
    inc r7                             ; STATUS
    ldi64 r11, _sha3_mmio_read8
    call.l r11
    cmpi r0, 0
    lbrne .sha3_begin_mmio_fail
    cmpi r1, 0x04
    lbrne .sha3_begin_protocol
    ldi64 r11, var_crypto_mode
    str r11, r13
    ldi64 r11, var_crypto_phase
    ldi r1, 1
    str r11, r1                       ; absorb
    ldi64 r11, var_crypto_window_offset
    ldi r1, 0
    str r11, r1
    ldi r0, 0
    br .sha3_begin_return
.sha3_begin_protocol:
    ldi r13, 6
    ldi64 r11, _sha3_fail_cleanup
    call.l r11
    br .sha3_begin_return
.sha3_begin_mmio_fail:
    mov r13, r0
    ldi64 r11, _sha3_fail_cleanup
    call.l r11
    br .sha3_begin_return
.sha3_begin_unsupported:
    ldi r0, 1
    br .sha3_begin_return
.sha3_begin_range:
    ldi r0, 3
.sha3_begin_return:
    ldi64 r11, _crc_push_status
    call.l r11
    ret.l

; SHA3-UPDATE ( src len -- status )
w_sha3_update:
    ldn r10, r14
    addi r14, 8
    ldn r9, r14
    addi r14, 8
    ldi64 r11, 0xFFFF_FF00_0000_0360
    ldn r0, r11
    andi r0, 0x02
    cmpi r0, 0
    lbreq .sha3_update_unsupported
    ldi64 r11, _crypto_require_owner
    call.l r11
    cmpi r0, 0
    lbrne .sha3_update_return
    ldi64 r11, var_crypto_owner_kind
    ldn r0, r11
    cmpi r0, 1
    brne .sha3_update_state_fail
    ldi64 r11, var_crypto_phase
    ldn r0, r11
    cmpi r0, 1
    brne .sha3_update_state_fail
    cmpi r10, 0
    lbrmi .sha3_update_range_fail
    cmpi r10, 0
    breq .sha3_update_ok
    ldi64 r11, _crypto_span_status
    call.l r11
    cmpi r0, 0
    brne .sha3_update_checked_fail
    ldi64 r7, 0xFFFF_FF00_0000_0788
    ldi r12, 0
.sha3_update_feed_loop:
    mov r13, r9
    add r13, r12
    ld.b r1, r13
    ldi64 r11, _sha3_mmio_write8
    call.l r11
    cmpi r0, 0
    brne .sha3_update_wait_fail
    inc r12
    cmp r12, r10
    brcc .sha3_update_feed_loop
    ldi r13, 0x04
    ldi r12, 0x05
    ldi64 r11, _sha3_wait_status
    call.l r11
    cmpi r0, 0
    brne .sha3_update_wait_fail
.sha3_update_ok:
    ldi r0, 0
    br .sha3_update_return
.sha3_update_state_fail:
    ldi r13, 2
    br .sha3_update_cleanup
.sha3_update_range_fail:
    ldi r13, 3
    br .sha3_update_cleanup
.sha3_update_checked_fail:
    mov r13, r0
    br .sha3_update_cleanup
.sha3_update_wait_fail:
    mov r13, r0
.sha3_update_cleanup:
    ldi64 r11, _sha3_fail_cleanup
    call.l r11
    br .sha3_update_return
.sha3_update_unsupported:
    ldi r0, 1
.sha3_update_return:
    ldi64 r11, _crc_push_status
    call.l r11
    ret.l

; SHA3-FINAL ( dst -- status )  Fixed SHA3 modes only.
w_sha3_final:
    ldn r9, r14
    addi r14, 8
    ldi64 r11, 0xFFFF_FF00_0000_0360
    ldn r0, r11
    andi r0, 0x02
    cmpi r0, 0
    lbreq .sha3_final_unsupported
    ldi64 r11, _crypto_require_owner
    call.l r11
    cmpi r0, 0
    lbrne .sha3_final_return
    ldi64 r11, var_crypto_owner_kind
    ldn r0, r11
    cmpi r0, 1
    lbrne .sha3_final_state_fail
    ldi64 r11, var_crypto_phase
    ldn r0, r11
    cmpi r0, 1
    lbrne .sha3_final_state_fail
    ldi64 r11, var_crypto_mode
    ldn r0, r11
    cmpi r0, 2
    lbrcs .sha3_final_state_fail
    ldi r10, 32
    cmpi r0, 1
    brne .sha3_final_span
    ldi r10, 64
.sha3_final_span:
    ldi64 r11, _crypto_span_status
    call.l r11
    cmpi r0, 0
    lbrne .sha3_final_checked_fail
    ldi64 r7, 0xFFFF_FF00_0000_0780
    ldi r1, 3
    ldi64 r11, _sha3_mmio_write8
    call.l r11
    cmpi r0, 0
    lbrne .sha3_final_wait_fail
    ldi r13, 0x06
    ldi r12, 0x05
    ldi64 r11, _sha3_wait_status
    call.l r11
    cmpi r0, 0
    lbrne .sha3_final_wait_fail

    ; Stage the whole digest before clearing hardware or touching caller RAM.
    ldi64 r7, 0xFFFF_FF00_0000_0790
    ldi64 r11, crypto_scratch
    ldi64 r1, var_crypto_mode
    ldn r0, r1
    ldi r10, 32
    cmpi r0, 1
    brne .sha3_final_stage
    ldi r10, 64
.sha3_final_stage:
    ldi r12, 0
.sha3_final_stage_loop:
    ldi64 r11, _sha3_mmio_read8
    call.l r11
    cmpi r0, 0
    brne .sha3_final_stage_fail
    ldi64 r11, crypto_scratch
    add r11, r12
    st.b r11, r1
    inc r7
    inc r12
    cmp r12, r10
    brcc .sha3_final_stage_loop
    ldi64 r11, _sha3_clear_hardware
    call.l r11
    cmpi r0, 0
    brne .sha3_final_clear_failed

    ; Publish while the guard is still held, then wipe and release.
    ldi64 r11, crypto_scratch
    ldi64 r1, var_crypto_mode
    ldn r0, r1
    ldi r10, 32
    cmpi r0, 1
    brne .sha3_final_publish
    ldi r10, 64
.sha3_final_publish:
    ldi r12, 0
.sha3_final_publish_loop:
    mov r13, r11
    add r13, r12
    ld.b r0, r13
    mov r13, r9
    add r13, r12
    st.b r13, r0
    inc r12
    cmp r12, r10
    brcc .sha3_final_publish_loop
    ldi64 r11, _crypto_finish_release
    call.l r11
    ldi r0, 0
    br .sha3_final_return
.sha3_final_state_fail:
    ldi r13, 2
    br .sha3_final_cleanup
.sha3_final_checked_fail:
    mov r13, r0
    br .sha3_final_cleanup
.sha3_final_wait_fail:
.sha3_final_stage_fail:
    mov r13, r0
.sha3_final_cleanup:
    ldi64 r11, _sha3_fail_cleanup
    call.l r11
    br .sha3_final_return
.sha3_final_clear_failed:
    ldi64 r11, _crypto_wipe_scratch
    call.l r11                         ; retain guard fail-closed
    br .sha3_final_return
.sha3_final_unsupported:
    ldi r0, 1
.sha3_final_return:
    ldi64 r11, _crc_push_status
    call.l r11
    ret.l

; SHAKE-FINAL ( -- status )  Finalize XOF and retain ownership.
w_shake_final:
    ldi64 r11, 0xFFFF_FF00_0000_0360
    ldn r0, r11
    andi r0, 0x02
    cmpi r0, 0
    lbreq .shake_final_unsupported
    ldi64 r11, _crypto_require_owner
    call.l r11
    cmpi r0, 0
    lbrne .shake_final_return
    ldi64 r11, var_crypto_owner_kind
    ldn r0, r11
    cmpi r0, 1
    lbrne .shake_final_state_fail
    ldi64 r11, var_crypto_phase
    ldn r0, r11
    cmpi r0, 1
    lbrne .shake_final_state_fail
    ldi64 r11, var_crypto_mode
    ldn r0, r11
    cmpi r0, 2
    brcc .shake_final_state_fail
    ldi64 r7, 0xFFFF_FF00_0000_0780
    ldi r1, 3
    ldi64 r11, _sha3_mmio_write8
    call.l r11
    cmpi r0, 0
    lbrne .shake_final_wait_fail
    ldi r13, 0x06
    ldi r12, 0x05
    ldi64 r11, _sha3_wait_status
    call.l r11
    cmpi r0, 0
    lbrne .shake_final_wait_fail
    ldi64 r11, var_crypto_phase
    ldi r1, 2                          ; squeeze/read
    str r11, r1
    ldi64 r11, var_crypto_window_offset
    ldi r1, 0
    str r11, r1
    ldi r0, 0
    br .shake_final_return
.shake_final_state_fail:
    ldi r13, 2
    br .shake_final_cleanup
.shake_final_wait_fail:
    mov r13, r0
.shake_final_cleanup:
    ldi64 r11, _sha3_fail_cleanup
    call.l r11
    br .shake_final_return
.shake_final_unsupported:
    ldi r0, 1
.shake_final_return:
    ldi64 r11, _crc_push_status
    call.l r11
    ret.l

; SHAKE-READ ( dst len -- status ), with len exactly 0..32.
w_shake_read:
    ldn r10, r14
    addi r14, 8
    ldn r9, r14
    addi r14, 8
    ldi64 r11, 0xFFFF_FF00_0000_0360
    ldn r0, r11
    andi r0, 0x02
    cmpi r0, 0
    lbreq .shake_read_unsupported
    ldi64 r11, _crypto_require_owner
    call.l r11
    cmpi r0, 0
    lbrne .shake_read_return
    ldi64 r11, var_crypto_owner_kind
    ldn r0, r11
    cmpi r0, 1
    lbrne .shake_read_state_fail
    ldi64 r11, var_crypto_phase
    ldn r0, r11
    cmpi r0, 2
    lbrne .shake_read_state_fail
    cmpi r10, 0
    lbrmi .shake_read_range_fail
    cmpi r10, 33
    lbrcs .shake_read_range_fail
    cmpi r10, 0
    lbreq .shake_read_ok
    ldi64 r11, _crypto_span_status
    call.l r11
    cmpi r0, 0
    lbrne .shake_read_checked_fail

    ; R12 = tentative hardware-window offset, R13 = staged byte count.
    ldi64 r11, var_crypto_window_offset
    ldn r12, r11
    ldi r13, 0
.shake_read_stage_outer:
    cmpi r12, 64
    brne .shake_read_have_window
    ldi64 r7, 0xFFFF_FF00_0000_0780
    ldi r1, 4
    ldi64 r11, _sha3_mmio_write8
    call.l r11
    cmpi r0, 0
    lbrne .shake_read_wait_fail
    subi r15, 8
    str r15, r10                       ; preserve requested length
    subi r15, 8
    str r15, r13                       ; preserve staged count
    ldi r13, 0x06
    ldi r12, 0x05
    ldi64 r11, _sha3_wait_status
    call.l r11
    ldn r13, r15
    ldi r1, 0
    str r15, r1
    addi r15, 8
    ldn r10, r15
    str r15, r1
    addi r15, 8
    cmpi r0, 0
    lbrne .shake_read_wait_fail
    ldi r12, 0
.shake_read_have_window:
    ; One byte at a time keeps the staging logic independent of alignment.
    ldi64 r7, 0xFFFF_FF00_0000_0790
    add r7, r12
    ldi64 r11, _sha3_mmio_read8
    call.l r11
    cmpi r0, 0
    lbrne .shake_read_wait_fail
    ldi64 r11, crypto_scratch
    add r11, r13
    st.b r11, r1
    inc r12
    inc r13
    cmp r13, r10
    lbrcc .shake_read_stage_outer

    ; Commit the logical cursor only after the complete chunk is staged.
    ldi64 r11, var_crypto_window_offset
    str r11, r12
    ldi64 r11, crypto_scratch
    ldi r13, 0
.shake_read_publish_loop:
    mov r7, r11
    add r7, r13
    ld.b r0, r7
    mov r7, r9
    add r7, r13
    st.b r7, r0
    inc r13
    cmp r13, r10
    brcc .shake_read_publish_loop
    ldi64 r11, _crypto_wipe_scratch
    call.l r11
.shake_read_ok:
    ldi r0, 0
    br .shake_read_return
.shake_read_state_fail:
    ldi r13, 2
    br .shake_read_cleanup
.shake_read_range_fail:
    ldi r13, 3
    br .shake_read_cleanup
.shake_read_checked_fail:
    mov r13, r0
    br .shake_read_cleanup
.shake_read_wait_fail:
    mov r13, r0
.shake_read_cleanup:
    ldi64 r11, _sha3_fail_cleanup
    call.l r11
    br .shake_read_return
.shake_read_unsupported:
    ldi r0, 1
.shake_read_return:
    ldi64 r11, _crc_push_status
    call.l r11
    ret.l

; SHA3-CLEAR ( -- status )  Idempotent after successful cleanup.
w_sha3_clear:
    ldi64 r11, 0xFFFF_FF00_0000_0360
    ldn r0, r11
    andi r0, 0x06                      ; SHA3_STREAM | KECCAK_F1600
    cmpi r0, 0
    lbreq .sha3_clear_unsupported
    ldi64 r11, var_crypto_owner_core
    ldn r0, r11
    ldi64 r1, 0xFFFF_FFFF_FFFF_FFFF
    cmp r0, r1
    brne .sha3_clear_owned
    ; Repeated cleanup is OK only when hardware is also unowned and idle.
    ldi64 r7, 0xFFFF_FF00_0000_0781
    ldi64 r11, _sha3_mmio_read8
    call.l r11
    cmpi r0, 0
    brne .sha3_clear_return
    cmpi r1, 0
    brne .sha3_clear_state
    ldi64 r11, _crypto_wipe_scratch
    call.l r11
    ldi64 r11, _crypto_reset_logical
    call.l r11
    ldi r0, 0
    br .sha3_clear_return
.sha3_clear_owned:
    ldi64 r11, _crypto_require_owner
    call.l r11
    cmpi r0, 0
    brne .sha3_clear_return
    ldi64 r11, _sha3_clear_hardware
    call.l r11
    cmpi r0, 0
    brne .sha3_clear_failed
    ldi64 r11, _crypto_finish_release
    call.l r11
    ldi r0, 0
    br .sha3_clear_return
.sha3_clear_failed:
    ldi64 r11, _crypto_wipe_scratch
    call.l r11                         ; retain guard fail-closed
    br .sha3_clear_return
.sha3_clear_state:
    ldi r0, 2
    br .sha3_clear_return
.sha3_clear_unsupported:
    ldi r0, 1
.sha3_clear_return:
    ldi64 r11, _crc_push_status
    call.l r11
    ret.l

; KECCAK-F1600 ( state-200 -- status )
w_keccak_f1600:
    ldn r9, r14
    addi r14, 8
    ldi64 r11, 0xFFFF_FF00_0000_0360
    ldn r0, r11
    andi r0, 0x04
    cmpi r0, 0
    lbreq .keccak_unsupported
    ldi r10, 200
    ldi64 r11, _crypto_span_status
    call.l r11
    cmpi r0, 0
    lbrne .keccak_return
    ldi64 r11, _crypto_guard_acquire
    call.l r11
    cmpi r0, 0
    lbrne .keccak_return
    ldi64 r11, var_crypto_owner_kind
    ldi r1, 2                          ; raw
    str r11, r1
    ldi64 r7, 0xFFFF_FF00_0000_0781
    ldi64 r11, _sha3_mmio_read8
    call.l r11
    cmpi r0, 0
    lbrne .keccak_wait_fail
    cmpi r1, 0
    lbrne .keccak_protocol_fail

    ; Load all 25 lanes through byte accesses so caller alignment is neutral.
    ldi r12, 0                         ; lane
.keccak_load_lane:
    ldi64 r7, 0xFFFF_FF00_0000_07D0   ; STATE_INDEX
    mov r1, r12
    ldi64 r11, _sha3_mmio_write8
    call.l r11
    cmpi r0, 0
    lbrne .keccak_wait_fail
    ldi r13, 0                         ; byte in lane
.keccak_load_byte:
    mov r7, r12
    lsli r7, 3
    add r7, r13
    add r7, r9
    ld.b r1, r7
    ldi64 r7, 0xFFFF_FF00_0000_07D8   ; STATE_DATA
    add r7, r13
    ldi64 r11, _sha3_mmio_write8
    call.l r11
    cmpi r0, 0
    lbrne .keccak_wait_fail
    inc r13
    cmpi r13, 8
    brcc .keccak_load_byte
    inc r12
    cmpi r12, 25
    brcc .keccak_load_lane

    ldi64 r7, 0xFFFF_FF00_0000_0780
    ldi r1, 6
    ldi64 r11, _sha3_mmio_write8
    call.l r11
    cmpi r0, 0
    lbrne .keccak_wait_fail
    ldi r13, 0x0A
    ldi r12, 0x09
    ldi64 r11, _sha3_wait_status
    call.l r11
    cmpi r0, 0
    lbrne .keccak_wait_fail

    ; Stage the complete returned state before clearing hardware.
    ldi r12, 0
.keccak_stage_lane:
    ldi64 r7, 0xFFFF_FF00_0000_07D0
    mov r1, r12
    ldi64 r11, _sha3_mmio_write8
    call.l r11
    cmpi r0, 0
    lbrne .keccak_wait_fail
    ldi r13, 0
.keccak_stage_byte:
    ldi64 r7, 0xFFFF_FF00_0000_07D8
    add r7, r13
    ldi64 r11, _sha3_mmio_read8
    call.l r11
    cmpi r0, 0
    lbrne .keccak_wait_fail
    mov r7, r12
    lsli r7, 3
    add r7, r13
    ldi64 r11, crypto_scratch
    add r11, r7
    st.b r11, r1
    inc r13
    cmpi r13, 8
    brcc .keccak_stage_byte
    inc r12
    cmpi r12, 25
    brcc .keccak_stage_lane
    ldi64 r11, _sha3_clear_hardware
    call.l r11
    cmpi r0, 0
    lbrne .keccak_clear_failed

    ldi64 r11, crypto_scratch
    ldi r12, 0
    ldi r13, 200                       ; CMPI is signed 8-bit; compare in-reg
.keccak_publish_loop:
    mov r7, r11
    add r7, r12
    ld.b r0, r7
    mov r7, r9
    add r7, r12
    st.b r7, r0
    inc r12
    cmp r12, r13
    brcc .keccak_publish_loop
    ldi64 r11, _crypto_finish_release
    call.l r11
    ldi r0, 0
    br .keccak_return
.keccak_protocol_fail:
    ldi r13, 6
    br .keccak_cleanup
.keccak_wait_fail:
    mov r13, r0
.keccak_cleanup:
    ldi64 r11, _sha3_fail_cleanup
    call.l r11
    br .keccak_return
.keccak_clear_failed:
    ldi64 r11, _crypto_wipe_scratch
    call.l r11                         ; retain guard fail-closed
    br .keccak_return
.keccak_unsupported:
    ldi r0, 1
.keccak_return:
    ldi64 r11, _crc_push_status
    call.l r11
    ret.l

; =====================================================================
;  Checked WOTS chain accelerator
; =====================================================================
; WOTS base = 0xFFFF_FF00_0000_08A0, exact size 32 bytes.
;   CONTEXT_ADDR +0x00..+0x07 (RW byte) 64-bit little-endian Bank 0 address
;   STEPS       +0x08         (RW byte) complete value 0..15
;   START       +0x09         (RW byte) complete value 0..15
;   CMD/STATUS  +0x0A         (W/R byte) 1 GO, 2 CLEAR / 0..3 phase
;   ERROR       +0x0B         (R byte)
;   CYCLES      +0x0C..+0x0F (R byte) diagnostic only
;   DOUT        +0x10..+0x1F (R byte) stable 16-byte terminal result
;
; WOTS-CHAIN uses an 80-byte private return-stack frame:
;   +00 context, +08 start, +16 steps, +24 destination,
;   +32 request deadline, +40 clear deadline, +48 saved PERF_CTRL bit 0,
;   +56 first/returned status, +64 wait start, +72 saved core R2.
; CALL.L temporarily grows R15 below this frame; every helper restores it.

; WOTS-CHAIN ( context-64 start steps dst-16 -- status )
w_wots_chain:
    subi r15, 80

    ; Consume the complete public signature before any checked return.
    ldn r0, r14                         ; destination
    addi r14, 8
    mov r11, r15
    addi r11, 24
    str r11, r0
    ldn r0, r14                         ; steps
    addi r14, 8
    mov r11, r15
    addi r11, 16
    str r11, r0
    ldn r0, r14                         ; start
    addi r14, 8
    mov r11, r15
    addi r11, 8
    str r11, r0
    ldn r0, r14                         ; context
    addi r14, 8
    str r15, r0

    ; Capability has strict priority over every malformed argument.
    ldi64 r11, 0xFFFF_FF00_0000_0360  ; SysInfo CRYPTO_CAPS
    ldn r0, r11
    andi r0, 0x08                      ; WOTS_CHAIN
    cmpi r0, 0
    lbreq .wots_unsupported

    ; Validate complete scalar cells.  The nonzero sum uses full-width
    ; arithmetic even though both independently checked operands fit a byte.
    mov r11, r15
    addi r11, 16
    ldn r12, r11                       ; steps
    cmpi r12, 0
    lbrmi .wots_range
    cmpi r12, 16
    lbrcs .wots_range
    mov r11, r15
    addi r11, 8
    ldn r13, r11                       ; start
    cmpi r13, 0
    lbrmi .wots_range
    cmpi r13, 16
    lbrcs .wots_range
    cmpi r12, 0
    breq .wots_scalars_ok
    add r13, r12
    cmpi r13, 16
    lbrcs .wots_range
.wots_scalars_ok:

    ; R2 is the per-core stack-zone top on secondary full cores, not the
    ; physical end of Bank 0.  The common span helper deliberately consumes
    ; R2 as its Bank 0 limit, so install the authoritative SysInfo geometry
    ; across both complete-span checks and restore the core ABI value before
    ; any guard or device mutation.
    mov r11, r15
    addi r11, 72
    str r11, r2
    ldi64 r11, 0xFFFF_FF00_0000_0308  ; SysInfo BANK0_SIZE
    ldn r2, r11

    ; The context first follows the common caller-readable protection policy,
    ; then the stricter WOTS physical-domain rule.  Its exclusive end must be
    ; nonwrapping and no greater than the advertised Bank 0 size now in R2.
    ldn r9, r15
    ldi r10, 64
    ldi64 r11, _crypto_span_status
    call.l r11
    cmpi r0, 0
    lbrne .wots_span_restore_return
    mov r7, r9
    addi r7, 64
    cmp r7, r9
    lbrcc .wots_span_restore_range
    cmp r7, r2
    breq .wots_context_ok
    brcc .wots_context_ok
    lbr .wots_span_restore_range
.wots_context_ok:

    ; Destination may use any caller-writable domain admitted by the common
    ; exact-span policy.  Context/destination overlap is deliberately legal.
    mov r11, r15
    addi r11, 24
    ldn r9, r11
    ldi r10, 16
    ldi64 r11, _crypto_span_status
    call.l r11
    cmpi r0, 0
    lbrne .wots_span_restore_return

    mov r11, r15
    addi r11, 72
    ldn r2, r11
    lbr .wots_spans_ok

.wots_span_restore_range:
    ldi r0, 3
.wots_span_restore_return:
    mov r11, r15
    addi r11, 72
    ldn r2, r11
    lbr .wots_return
.wots_spans_ok:

    ; Derive both exact BIOS deadlines from advertised NUM_BUS_PORTS:
    ;   beat = (N-1)*65790 + 257
    ;   request = beat*64 + steps*32 + 640
    ;   clear = beat + 224
    ; UMULH and monotonic unsigned-add checks reject every intermediate
    ; overflow.  The final sign checks enforce each bound below 2^63.
    ldi64 r11, 0xFFFF_FF00_0000_0368  ; SysInfo NUM_BUS_PORTS
    ldn r7, r11
    cmpi r7, 0
    lbreq .wots_topology_hardware
    dec r7
    ldi64 r1, 65790
    mov r12, r7
    umul r12, r1                       ; low base
    mov r13, r7
    umulh r13, r1                      ; high base
    cmpi r13, 0
    lbrne .wots_topology_hardware

    mov r7, r12
    ldi64 r1, 257
    add r12, r1                        ; beat
    cmp r12, r7
    lbrcc .wots_topology_hardware

    ldi r1, 64
    mov r9, r12
    umul r9, r1                        ; request low
    mov r10, r12
    umulh r10, r1                      ; request high
    cmpi r10, 0
    lbrne .wots_topology_hardware
    mov r11, r15
    addi r11, 16
    ldn r10, r11                       ; steps
    lsli r10, 5
    mov r7, r9
    add r9, r10
    cmp r9, r7
    lbrcc .wots_topology_hardware
    mov r7, r9
    ldi64 r1, 640
    add r9, r1
    cmp r9, r7
    lbrcc .wots_topology_hardware
    cmpi r9, 0
    lbrmi .wots_topology_hardware
    mov r11, r15
    addi r11, 32
    str r11, r9

    mov r7, r12
    ldi64 r1, 224
    add r7, r1
    cmp r7, r12
    lbrcc .wots_topology_hardware
    cmpi r7, 0
    lbrmi .wots_topology_hardware
    mov r11, r15
    addi r11, 40
    str r11, r7

    ; One nonblocking portable-guard attempt follows every pure preflight.
    ldi64 r11, _crypto_guard_acquire
    call.l r11
    cmpi r0, 0
    lbrne .wots_return
    ldi64 r11, _crypto_wipe_scratch
    call.l r11
    ldi64 r11, var_crypto_owner_kind
    ldi r1, 3                          ; WOTS
    str r11, r1

    ; PERF_CTRL bit 0 is caller state.  Enable without asserting reset bit 1,
    ; and route every subsequent path through an exact saved-bit restoration.
    csrr r0, 0x6C
    andi r0, 1
    mov r11, r15
    addi r11, 48
    str r11, r0
    mov r1, r0
    ori r1, 1
    csrw 0x6C, r1

    ; A coherent checked transaction starts only from IDLE with ERROR=0.
_wots_initial_status_address:
    ldi64 r7, 0xFFFF_FF00_0000_08AA
    ldi64 r11, _sha3_mmio_read8
    call.l r11
    cmpi r0, 0
    lbrne .wots_begin_cleanup
    cmpi r1, 0
    lbrne .wots_protocol_cleanup
    inc r7                               ; ERROR
    ldi64 r11, _sha3_mmio_read8
    call.l r11
    cmpi r0, 0
    lbrne .wots_begin_cleanup
    cmpi r1, 0
    lbrne .wots_protocol_cleanup

    ; Program the complete context address little-endian with byte stores.
    ldn r13, r15
    ldi r12, 0
_wots_context_program_address:
    ldi64 r7, 0xFFFF_FF00_0000_08A0
.wots_context_program_loop:
    mov r1, r13
    andi r1, 0xFF
    ldi64 r11, _sha3_mmio_write8
    call.l r11
    cmpi r0, 0
    lbrne .wots_begin_cleanup
    lsri r13, 8
    inc r7
    inc r12
    cmpi r12, 8
    brcc .wots_context_program_loop

    mov r11, r15
    addi r11, 16
    ldn r1, r11                       ; STEPS
_wots_steps_program_address:
    ldi64 r7, 0xFFFF_FF00_0000_08A8
    ldi64 r11, _sha3_mmio_write8
    call.l r11
    cmpi r0, 0
    lbrne .wots_begin_cleanup
    mov r11, r15
    addi r11, 8
    ldn r1, r11                       ; START
    inc r7
    ldi64 r11, _sha3_mmio_write8
    call.l r11
    cmpi r0, 0
    lbrne .wots_begin_cleanup

    ; Acknowledged GO precedes the request-deadline start sample.
    inc r7                              ; CMD/STATUS
    ldi r1, 1                           ; GO
    ldi64 r11, _sha3_mmio_write8
    call.l r11
    cmpi r0, 0
    lbrne .wots_begin_cleanup
    csrr r0, 0x68
    mov r11, r15
    addi r11, 64
    str r11, r0

    ; Each sample reads STATUS and immediately observes elapsed PERF cycles.
    ; BUSY is classified from that completed STATUS read alone: a later ERROR
    ; read could race a BUSY-to-ERROR transition and manufacture a false pair.
    ; Terminal states persist, so only they receive the checked ERROR read.
    ; Protocol validation precedes the saved elapsed decision.
.wots_request_wait:
_wots_request_status_address:
    ldi64 r7, 0xFFFF_FF00_0000_08AA
    ldi64 r11, _sha3_mmio_read8
    call.l r11
    cmpi r0, 0
    lbrne .wots_begin_cleanup
    mov r13, r1                         ; sampled status
    ; CSRR's architectural register field is only three bits (R0..R7).
    ; Read through R0, then preserve the sample in the WOTS elapsed register.
    csrr r0, 0x68
    mov r12, r0
    mov r11, r15
    addi r11, 64
    ldn r7, r11
    sub r12, r7                         ; modulo-2^64 elapsed
    cmpi r13, 4
    lbrcs .wots_protocol_cleanup
    cmpi r13, 0
    lbreq .wots_protocol_cleanup        ; unexpected IDLE after GO
    cmpi r13, 1
    lbreq .wots_request_busy

    ; DONE/ERROR persist until CLEAR, so this ERROR byte belongs to the
    ; terminal STATUS sample even if the read takes additional bus cycles.
_wots_request_error_address:
    ldi64 r7, 0xFFFF_FF00_0000_08AB
    ldi64 r11, _sha3_mmio_read8
    call.l r11
    cmpi r0, 0
    lbrne .wots_begin_cleanup
    mov r10, r1                         ; terminal error
    cmpi r13, 2
    lbreq .wots_request_done

    ; ERROR is valid only with one defined nonzero code 1..9.
    cmpi r10, 0
    lbreq .wots_protocol_cleanup
    cmpi r10, 10
    lbrcs .wots_protocol_cleanup
    mov r11, r15
    addi r11, 32
    ldn r7, r11
    cmp r12, r7
    breq .wots_request_error_in_time
    brcc .wots_request_error_in_time
    lbr .wots_timeout_cleanup
.wots_request_error_in_time:
    cmpi r10, 2
    lbreq .wots_owner_cleanup
    cmpi r10, 7
    lbreq .wots_timeout_cleanup
    cmpi r10, 8
    lbreq .wots_timeout_cleanup
    lbr .wots_protocol_cleanup

.wots_request_busy:
    mov r11, r15
    addi r11, 32
    ldn r7, r11
    cmp r12, r7
    lbrcs .wots_timeout_cleanup         ; BUSY at equality times out
    lbr .wots_request_wait

.wots_request_done:
    cmpi r10, 0
    lbrne .wots_protocol_cleanup
    mov r11, r15
    addi r11, 32
    ldn r7, r11
    cmp r12, r7
    breq .wots_stage_result             ; terminal at equality wins
    brcc .wots_stage_result
    lbr .wots_timeout_cleanup

    ; Stage all DOUT before CLEAR and before any caller-visible store.
.wots_stage_result:
    ldi r12, 0
_wots_dout_address:
    ldi64 r7, 0xFFFF_FF00_0000_08B0
.wots_stage_loop:
    ldi64 r11, _sha3_mmio_read8
    call.l r11
    cmpi r0, 0
    lbrne .wots_begin_cleanup
    ldi64 r11, crypto_scratch
    add r11, r12
    st.b r11, r1
    inc r7
    inc r12
    cmpi r12, 16
    brcc .wots_stage_loop
    ldi r0, 0
    lbr .wots_begin_cleanup

.wots_owner_cleanup:
    ldi r0, 2
    lbr .wots_begin_cleanup
.wots_timeout_cleanup:
    ldi r0, 5
    lbr .wots_begin_cleanup
.wots_protocol_cleanup:
    ldi r0, 6

    ; Save the first result, issue CLEAR, and take an independent start sample
    ; only after that command is acknowledged.  Cleanup failure overrides it.
.wots_begin_cleanup:
    mov r11, r15
    addi r11, 56
    str r11, r0
_wots_clear_command_address:
    ldi64 r7, 0xFFFF_FF00_0000_08AA
    ldi r1, 2                           ; CLEAR
    ldi64 r11, _sha3_mmio_write8
    call.l r11
    cmpi r0, 0
    lbrne .wots_clear_failed
    csrr r0, 0x68
    mov r11, r15
    addi r11, 64
    str r11, r0

.wots_clear_wait:
_wots_clear_status_address:
    ldi64 r7, 0xFFFF_FF00_0000_08AA
    ldi64 r11, _sha3_mmio_read8
    call.l r11
    cmpi r0, 0
    lbrne .wots_clear_failed
    mov r13, r1                         ; sampled status
    ; As in the request poll, use an encodable CSR destination explicitly.
    csrr r0, 0x68
    mov r12, r0
    mov r11, r15
    addi r11, 64
    ldn r7, r11
    sub r12, r7
    ; Classify the completed STATUS read before consulting elapsed time.
    ; As above, do not pair BUSY with an ERROR read taken after a possible
    ; transition.  IDLE persists and is the only clear terminal worth reading.
    cmpi r13, 4
    lbrcs .wots_clear_protocol_failed
    cmpi r13, 0
    breq .wots_clear_idle
    cmpi r13, 1
    breq .wots_clear_busy
    lbr .wots_clear_protocol_failed     ; every other non-BUSY state fails

.wots_clear_busy:
    mov r11, r15
    addi r11, 40
    ldn r7, r11
    cmp r12, r7
    lbrcs .wots_clear_timeout           ; BUSY at equality times out
    lbr .wots_clear_wait

.wots_clear_idle:
_wots_clear_error_address:
    ldi64 r7, 0xFFFF_FF00_0000_08AB
    ldi64 r11, _sha3_mmio_read8
    call.l r11
    cmpi r0, 0
    lbrne .wots_clear_failed
    cmpi r1, 0
    brne .wots_clear_protocol_failed
    mov r11, r15
    addi r11, 40
    ldn r7, r11
    cmp r12, r7
    breq .wots_clear_complete           ; IDLE at equality wins
    brcc .wots_clear_complete
    lbr .wots_clear_timeout             ; late IDLE remains fail-closed

.wots_clear_protocol_failed:
    ldi r0, 6
    lbr .wots_clear_failed
.wots_clear_timeout:
    ldi r0, 5

    ; No proved IDLE: restore caller PERF state, wipe scratch, and deliberately
    ; retain owner kind 3 plus spinlock 8 until machine reset.
.wots_clear_failed:
    mov r11, r15
    addi r11, 56
    str r11, r0                         ; cleanup failure has precedence
    mov r11, r15
    addi r11, 48
    ldn r1, r11
    csrw 0x6C, r1
    ldi64 r11, _crypto_wipe_scratch
    call.l r11
    mov r11, r15
    addi r11, 56
    ldn r0, r11
    lbr .wots_return

    ; Proved IDLE permits publication only on the successful checked-return
    ; path, followed by ordinary release.  The sixteen caller stores are not
    ; an inter-core atomic memory transaction.
.wots_clear_complete:
    mov r11, r15
    addi r11, 56
    ldn r0, r11
    cmpi r0, 0
    brne .wots_release_failure
    ldi64 r11, crypto_scratch
    mov r7, r15
    addi r7, 24
    ldn r9, r7                          ; destination
    ldi r12, 0
.wots_publish_loop:
    ld.b r1, r11
    st.b r9, r1
    inc r11
    inc r9
    inc r12
    cmpi r12, 16
    brcc .wots_publish_loop

.wots_release_failure:
    ; Restore PERF before guard release can re-enable the caller's interrupts.
    mov r11, r15
    addi r11, 48
    ldn r1, r11
    csrw 0x6C, r1
    ldi64 r11, _crypto_finish_release
    call.l r11
    mov r11, r15
    addi r11, 56
    ldn r0, r11
    lbr .wots_return

.wots_topology_hardware:
    ldi r0, 6
    lbr .wots_return
.wots_range:
    ldi r0, 3
    lbr .wots_return
.wots_unsupported:
    ldi r0, 1

    ; Erase frame-resident addresses, bounds, and saved timing state on every
    ; return.  R13 carries only the public status across this local wipe.
.wots_return:
    mov r13, r0
    mov r11, r15
    ldi r12, 10
    ldi r1, 0
.wots_frame_wipe_loop:
    str r11, r1
    addi r11, 8
    dec r12
    cmpi r12, 0
    brne .wots_frame_wipe_loop
    addi r15, 80
    ; Push the public status inline.  Calling the generic helper here would
    ; write its return address back into the high qword of the erased frame.
    mov r0, r13
    subi r14, 8
    str r14, r0
    ret.l

; Diagnostic raw register queries retained outside the checked transaction
; surface.  They do not acquire, advance, or release the portable guard.
w_sha3_status_fetch:
    ldi64 r11, 0xFFFF_FF00_0000_0781
    ld.b r0, r11
    subi r14, 8
    str r14, r0
    ret.l

w_sha3_mode_fetch:
    ldi64 r11, 0xFFFF_FF00_0000_0782
    ld.b r0, r11
    subi r14, 8
    str r14, r0
    ret.l

; =====================================================================
;  SHA-256 Engine — ISA instructions (EXT.CRYPTO FB 10-16)
; =====================================================================
; SHA-256 uses scoped ISA transactions.  No MMIO peripheral or global
; streaming buffer participates in the ABI.  Architectural engine state
; lives in tile accumulators (acc[0..3]) and CSRs:
;   CSR 0x82 = SHA_MODE   (0=SHA-256, 1=SHA-384, 2=SHA-512)
;   CSR 0x83 = SHA_MSGLEN  (message length low 64 bits)
;   CSR 0x84 = SHA_MSGLEN_HI (message length high 64 bits)
;
;   SHA.INIT  imm8  — load IV for mode imm8[1:0]
;   SHA.ROUND        — one compression round (explicit)
;   SHA.PAD          — write FIPS-180 padding
;   SHA.DIN   Rd, Rs — write Rs[7:0] to block buffer at R0 offset
;   SHA.DOUT  Rd, Rs — read hash word Rs[2:0] → Rd (32-bit)
;   SHA.FINAL        — auto-pad + final compress
;   SHA.RELEASE      — release micro-cluster ownership (full-core no-op)
;
; Each architectural core owns a 256-byte RAM context:
;   +0x00  packed H0..H7 in ACC0..ACC3 (4 qwords)
;   +0x20  message length, low/high     (2 qwords, bits)
;   +0x30  partial-block offset         (qword, 0..63)
;   +0x38  active marker                (qword, 0 or 1)
;   +0x40  partial/data block           (64 bytes)
;   +0x80  staged digest                (32 bytes)
;   +0xA0  reserved/scrubbed            (96 bytes)
;
; _sha256_engine is the only routine that installs saved mode-0 state in
; the shared SHA bank.  It preserves the caller's ACC0..ACC3, TSRC0, and
; exact interrupt-enable state, stages FINAL output while still owner,
; scrubs the SHA-visible state, and issues SHA.RELEASE last.

; Erase all 16 per-core contexts on every primary-core boot.
sha256_wipe_all_contexts:
    ldi64 r7, sha256_contexts
    ldi64 r12, 512                     ; 16 * 256 / 8 qwords
    ldi r1, 0
.sha256_wipe_all_loop:
    str r7, r1
    addi r7, 8
    dec r12
    cmpi r12, 0
    brne .sha256_wipe_all_loop
    ret.l

; Resolve this core's private context into R10.
; Clobbers R0.
_sha256_context:
    csrr r0, 0x20                      ; COREID
    andi r0, 0x0F                      ; architectural cores are 0..15
    lsli r0, 8                         ; * 256
    ldi64 r10, sha256_contexts
    add r10, r0
    ret.l

; Wipe the 256-byte context at R10.
; Clobbers R0, R7, R12.
_sha256_wipe_context:
    mov r7, r10
    ldi r0, 0
    ldi r12, 32
.sha256_wipe_context_loop:
    str r7, r0
    addi r7, 8
    dec r12
    cmpi r12, 0
    brne .sha256_wipe_context_loop
    ret.l

; Run one bounded SHA-256 engine transaction.
;   R10 = per-core context
;   R13 = 0 INIT, 1 COMPRESS full data block, 2 FINAL into stage, 3 CLEAR
; Clobbers low scratch registers.  Preserves exact caller ACC0..ACC3,
; TSRC0, and interrupt-enable state.
_sha256_engine:
    csrr r0, 0x09
    subi r15, 8
    str r15, r0                       ; saved IE
    di

    csrr r0, 0x19
    subi r15, 8
    str r15, r0                       ; outer ACC0
    csrr r0, 0x1A
    subi r15, 8
    str r15, r0                       ; outer ACC1
    csrr r0, 0x1B
    subi r15, 8
    str r15, r0                       ; outer ACC2
    csrr r0, 0x1C
    subi r15, 8
    str r15, r0                       ; outer ACC3
    csrr r0, 0x16
    subi r15, 8
    str r15, r0                       ; outer TSRC0

    cmpi r13, 0
    lbreq .sha256_engine_init
    cmpi r13, 3
    lbreq .sha256_engine_clear

    ; COMPRESS and FINAL acquire a fresh transaction, then restore the
    ; complete saved digest and bit length.
    sha.init 0
    mov r7, r10
    ldn r0, r7
    csrw 0x19, r0
    addi r7, 8
    ldn r0, r7
    csrw 0x1A, r0
    addi r7, 8
    ldn r0, r7
    csrw 0x1B, r0
    addi r7, 8
    ldn r0, r7
    csrw 0x1C, r0
    addi r7, 8
    ldn r0, r7
    csrw 0x83, r0                     ; message length low
    addi r7, 8
    ldn r0, r7
    csrw 0x84, r0                     ; message length high (must be zero)

    mov r7, r10
    addi r7, 64
    csrw 0x16, r7                     ; TSRC0 = trusted data block

    cmpi r13, 1
    breq .sha256_engine_compress

    ; FINAL: restore the partial offset and stage all eight digest words.
    mov r7, r10
    addi r7, 48
    ldn r0, r7
    sha.final

    mov r12, r10
    addi r12, 128                     ; trusted digest stage
    ldi r1, 0
.sha256_stage_word_loop:
    sha.dout r7, r1
    mov r0, r12
    addi r0, 3
    ldi r9, 4
.sha256_stage_byte_loop:
    st.b r0, r7                       ; low byte goes to end of BE word
    lsri r7, 8
    dec r0
    dec r9
    cmpi r9, 0
    brne .sha256_stage_byte_loop
    addi r12, 4
    addi r1, 1
    cmpi r1, 8
    brcc .sha256_stage_word_loop
    lbr .sha256_engine_cleanup

.sha256_engine_compress:
    ldi r0, 0
    sha.round

    ; Persist the packed 256-bit chaining value before releasing.
    mov r7, r10
    csrr r0, 0x19
    str r7, r0
    addi r7, 8
    csrr r0, 0x1A
    str r7, r0
    addi r7, 8
    csrr r0, 0x1B
    str r7, r0
    addi r7, 8
    csrr r0, 0x1C
    str r7, r0
    mov r7, r10
    addi r7, 48
    ldi r0, 0
    str r7, r0                        ; partial offset = 0
    lbr .sha256_engine_cleanup

.sha256_engine_init:
    sha.init 0
    mov r7, r10
    csrr r0, 0x19
    str r7, r0
    addi r7, 8
    csrr r0, 0x1A
    str r7, r0
    addi r7, 8
    csrr r0, 0x1B
    str r7, r0
    addi r7, 8
    csrr r0, 0x1C
    str r7, r0
    addi r7, 8
    csrr r0, 0x83
    str r7, r0
    addi r7, 8
    csrr r0, 0x84
    str r7, r0
    addi r7, 8
    ldi r0, 0
    str r7, r0                        ; partial offset
    addi r7, 8
    ldi r0, 1
    str r7, r0                        ; active marker
    lbr .sha256_engine_cleanup

.sha256_engine_clear:
    sha.init 0
    ldi r0, 0
    lbr .sha256_engine_cleanup

.sha256_engine_cleanup:
    ; Remove all mode-0 material before restoring the caller's independent
    ; accumulator transaction.
    ldi r0, 0
    csrw 0x19, r0
    csrw 0x1A, r0
    csrw 0x1B, r0
    csrw 0x1C, r0
    csrw 0x82, r0
    csrw 0x83, r0
    csrw 0x84, r0
    csrw 0x16, r0

    ; Restore and erase every return-stack snapshot.
    ldn r0, r15
    csrw 0x16, r0
    ldi r7, 0
    str r15, r7
    addi r15, 8
    ldn r0, r15
    csrw 0x1C, r0
    str r15, r7
    addi r15, 8
    ldn r0, r15
    csrw 0x1B, r0
    str r15, r7
    addi r15, 8
    ldn r0, r15
    csrw 0x1A, r0
    str r15, r7
    addi r15, 8
    ldn r0, r15
    csrw 0x19, r0
    str r15, r7
    addi r15, 8
    ldn r1, r15                       ; exact prior IE value
    str r15, r7
    addi r15, 8

    ldi r0, 0
    sha.release
    csrw 0x09, r1
    ret.l

; Return R0 as a Forth status cell.
_sha256_return_status:
    subi r14, 8
    str r14, r0
    ret.l

; Return R0=1 when [R9,R9+R12) intersects any byte of either complete
; all-core SHA-2 context arena, otherwise R0=0.  The physical-span
; preflight has already excluded address wrap.  A zero-length span never
; aliases.  SHA-256 and SHA-512 share this decision so neither algorithm can
; expose or overwrite the other algorithm's private state.
_sha2_context_alias:
    cmpi r12, 0
    breq .sha2_alias_no
    mov r13, r9
    add r13, r12                       ; caller end, exclusive

    ldi64 r7, sha256_contexts
    ldi64 r1, 4096
    add r1, r7                         ; SHA-256 arena end, exclusive
    cmp r9, r1
    brcc .sha2_alias_sha256_start_before_end
    br .sha2_alias_check_sha512
.sha2_alias_sha256_start_before_end:
    cmp r7, r13
    brcc .sha2_alias_yes

.sha2_alias_check_sha512:
    ldi64 r7, sha512_contexts
    ldi64 r1, 8192
    add r1, r7                         ; SHA-512 arena end, exclusive
    cmp r9, r1
    brcc .sha2_alias_sha512_start_before_end
    br .sha2_alias_no
.sha2_alias_sha512_start_before_end:
    cmp r7, r13
    brcc .sha2_alias_yes

.sha2_alias_no:
    ldi r0, 0
    ret.l
.sha2_alias_yes:
    ldi r0, 1
    ret.l

; Validate a complete SHA-2 caller span without requiring or mutating an
; active hash context.
;   R9  = first byte
;   R12 = byte count
;   Returns R0 = 0 OK, 2 RANGE, or 3 CONTEXT-ALIAS.
;   Preserves R9, R10, R12, and the exact return-stack depth/content.
; disk_dma_span_status's private 5/6 results are normalized to public RANGE.
_sha2_span_status:
    cmpi r12, 0
    breq .sha2_span_ok

    ; Preserve both the caller's R10 and length across the generic physical
    ; helper, and erase the temporary return-stack cells before restoring SP.
    subi r15, 8
    str r15, r10
    subi r15, 8
    str r15, r12
    mov r10, r12
    ldi64 r11, disk_dma_span_status
    call.l r11
    ldn r12, r15
    ldi r7, 0
    str r15, r7
    addi r15, 8
    ldn r10, r15
    str r15, r7
    addi r15, 8
    cmpi r0, 0
    brne .sha2_span_range

    ldi64 r11, _sha2_context_alias
    call.l r11
    cmpi r0, 0
    brne .sha2_span_alias

.sha2_span_ok:
    ldi r0, 0
    ret.l
.sha2_span_range:
    ldi r0, 2
    ret.l
.sha2_span_alias:
    ldi r0, 3
    ret.l

; SHA2-SPAN-STATUS ( addr len -- status )
; Pure pre-INIT qualification of a complete physical caller span.
w_sha2_span_status:
    ldn r12, r14
    addi r14, 8
    ldn r9, r14
    addi r14, 8
    ldi64 r11, _sha2_span_status
    call.l r11
    subi r14, 8
    str r14, r0
    ret.l

; Abort and erase the context at R10 without publishing a status.
_sha256_abort:
    ldi64 r11, _sha256_wipe_context
    call.l r11
    ldi r13, 3
    ldi64 r11, _sha256_engine
    call.l r11
    ldi64 r11, _sha256_wipe_context
    call.l r11
    ret.l

; SHA256-INIT ( -- status )
w_sha256_init:
    ldi64 r11, _sha256_context
    call.l r11
    ldi64 r11, _sha256_wipe_context
    call.l r11
    ldi r13, 0
    ldi64 r11, _sha256_engine
    call.l r11
    ldi r0, 0
    lbr _sha256_return_status

; SHA256-UPDATE ( addr len -- status )
; Status: 0 OK, 1 STATE, 2 RANGE, 3 CONTEXT-ALIAS, 4 LENGTH-OVERFLOW.
w_sha256_update:
    ldn r12, r14                       ; complete caller length
    addi r14, 8
    ldn r9, r14                        ; caller source
    addi r14, 8

    ldi64 r11, _sha256_context
    call.l r11
    mov r7, r10
    addi r7, 56
    ldn r0, r7
    cmpi r0, 1
    lbrne .sha256_update_state_fail

    ; A SHA-256 context may never carry a nonzero high bit-length word.
    mov r7, r10
    addi r7, 40
    ldn r0, r7
    cmpi r0, 0
    lbrne .sha256_update_length_fail
    addi r7, 8
    ldn r0, r7                         ; partial offset
    cmpi r0, 64
    brcc .sha256_update_offset_ok
    lbr .sha256_update_state_fail
.sha256_update_offset_ok:
    ; Saved bit length must describe exactly the buffered-byte position.
    ; Reject non-byte-aligned or internally inconsistent private state
    ; before even a zero-length UPDATE can report success.
    mov r7, r10
    addi r7, 32
    ldn r1, r7                         ; bit length low
    mov r13, r1
    andi r13, 7
    cmpi r13, 0
    lbrne .sha256_update_state_fail
    ldi r7, 3
    shr r1, r7
    andi r1, 63
    cmp r0, r1
    lbrne .sha256_update_state_fail
    cmpi r12, 0
    lbreq .sha256_update_ok

    ; Qualify the complete physical span and reject both SHA-2 arenas.
    ; The helper preserves this context pointer and the caller length.
    ldi64 r11, _sha2_span_status
    call.l r11
    cmpi r0, 2
    lbreq .sha256_update_range_fail
    cmpi r0, 3
    lbreq .sha256_update_alias_fail

    ; SHA-256 uses a single 64-bit bit length.  Reject len*8 when it has a
    ; high component or when adding the low component wraps.
    mov r13, r12
    ldi r1, 61
    shr r13, r1
    cmpi r13, 0
    lbrne .sha256_update_length_fail
    mov r7, r12
    lsli r7, 3
    mov r11, r10
    addi r11, 32
    ldn r0, r11                       ; old low
    mov r1, r0
    add r7, r0                        ; candidate low
    cmp r7, r1
    lbrcc .sha256_update_length_fail
    str r11, r7

.sha256_update_chunk:
    ; chunk = min(remaining, 64 - partial_offset)
    mov r7, r10
    addi r7, 48
    ldn r0, r7
    ldi r1, 64
    sub r1, r0
    cmp r12, r1
    brcc .sha256_update_use_remaining
    mov r13, r1
    br .sha256_update_have_chunk
.sha256_update_use_remaining:
    mov r13, r12
.sha256_update_have_chunk:
    mov r7, r10
    addi r7, 64
    add r7, r0
    mov r1, r13
.sha256_update_copy_loop:
    ld.b r0, r9
    st.b r7, r0
    inc r9
    inc r7
    dec r1
    cmpi r1, 0
    brne .sha256_update_copy_loop
    sub r12, r13

    mov r7, r10
    addi r7, 48
    ldn r0, r7
    add r0, r13
    str r7, r0
    ldi r1, 64
    cmp r0, r1
    lbrne .sha256_update_after_compress

    subi r15, 8
    str r15, r9
    subi r15, 8
    str r15, r12
    ldi r13, 1
    ldi64 r11, _sha256_engine
    call.l r11
    ldn r12, r15
    ldi r0, 0
    str r15, r0
    addi r15, 8
    ldn r9, r15
    str r15, r0
    addi r15, 8

    ; A compressed block is no longer persistent context.
    mov r7, r10
    addi r7, 64
    ldi r1, 8
.sha256_update_data_wipe_loop:
    str r7, r0
    addi r7, 8
    dec r1
    cmpi r1, 0
    brne .sha256_update_data_wipe_loop

.sha256_update_after_compress:
    cmpi r12, 0
    lbrne .sha256_update_chunk
.sha256_update_ok:
    ldi r0, 0
    lbr _sha256_return_status

.sha256_update_state_fail:
    ldi64 r11, _sha256_abort
    call.l r11
    ldi r0, 1
    lbr _sha256_return_status
.sha256_update_range_fail:
    ldi64 r11, _sha256_context
    call.l r11
    ldi64 r11, _sha256_abort
    call.l r11
    ldi r0, 2
    lbr _sha256_return_status
.sha256_update_alias_fail:
    ldi64 r11, _sha256_abort
    call.l r11
    ldi r0, 3
    lbr _sha256_return_status
.sha256_update_length_fail:
    ldi64 r11, _sha256_abort
    call.l r11
    ldi r0, 4
    lbr _sha256_return_status

; SHA256-FINAL ( dst -- status )
; Failure never publishes a digest and always aborts/wipes.
w_sha256_final:
    ldn r9, r14
    addi r14, 8
    ldi64 r11, _sha256_context
    call.l r11
    mov r7, r10
    addi r7, 56
    ldn r0, r7
    cmpi r0, 1
    lbrne .sha256_final_state_fail
    mov r7, r10
    addi r7, 40
    ldn r0, r7
    cmpi r0, 0
    lbrne .sha256_final_length_fail
    addi r7, 8
    ldn r0, r7
    cmpi r0, 64
    brcc .sha256_final_offset_ok
    lbr .sha256_final_state_fail
.sha256_final_offset_ok:
    ; The low bit length must be byte-aligned and agree with the exact
    ; partial-block offset before any destination preflight or publication.
    mov r7, r10
    addi r7, 32
    ldn r1, r7
    mov r13, r1
    andi r13, 7
    cmpi r13, 0
    lbrne .sha256_final_state_fail
    ldi r7, 3
    shr r1, r7
    andi r1, 63
    cmp r0, r1
    lbrne .sha256_final_state_fail

    ; Validate all 32 output bytes and reject both SHA-2 context arenas
    ; before entering mode 0.
    ldi r12, 32
    ldi64 r11, _sha2_span_status
    call.l r11
    cmpi r0, 2
    lbreq .sha256_final_range_fail
    cmpi r0, 3
    lbreq .sha256_final_alias_fail

    subi r15, 8
    str r15, r9
    ldi r13, 2
    ldi64 r11, _sha256_engine
    call.l r11
    ldn r9, r15
    ldi r0, 0
    str r15, r0
    addi r15, 8

    ; Publish only after caller state is restored and ownership released.
    mov r7, r10
    addi r7, 128
    ldi r12, 32
.sha256_final_publish_loop:
    ld.b r0, r7
    st.b r9, r0
    inc r7
    inc r9
    dec r12
    cmpi r12, 0
    brne .sha256_final_publish_loop
    ldi64 r11, _sha256_wipe_context
    call.l r11
    ldi r0, 0
    lbr _sha256_return_status

.sha256_final_state_fail:
    ldi64 r11, _sha256_abort
    call.l r11
    ldi r0, 1
    lbr _sha256_return_status
.sha256_final_range_fail:
    ldi64 r11, _sha256_context
    call.l r11
    ldi64 r11, _sha256_abort
    call.l r11
    ldi r0, 2
    lbr _sha256_return_status
.sha256_final_alias_fail:
    ldi64 r11, _sha256_abort
    call.l r11
    ldi r0, 3
    lbr _sha256_return_status
.sha256_final_length_fail:
    ldi64 r11, _sha256_abort
    call.l r11
    ldi r0, 4
    lbr _sha256_return_status

; SHA256-CLEAR ( -- status )
; Idempotent explicit abort; never leaves a cluster SHA owner.
w_sha256_clear:
    ldi64 r11, _sha256_context
    call.l r11
    ldi64 r11, _sha256_abort
    call.l r11
    ldi r0, 0
    lbr _sha256_return_status

; =====================================================================
;  SHA-512 and SHA-384 streaming — scoped EXT.CRYPTO mode-2 transactions
; =====================================================================
; SHA-512 needs all eight 64-bit digest words.  H0..H3 occupy ACC0..ACC3
; and H4..H7 occupy R16..R19, which are live BIOS runtime registers.
; Consequently no mode-2 state is allowed to survive a BIOS return.
;
; SHA-384 is SHA-512 from its own initial value, truncated to six words
; (FIPS 180-4 section 6.5).  SHA384-INIT takes that value from mode 1;
; every later step restores the saved words into mode 2, so one context,
; SHA512-UPDATE and SHA512-CLEAR serve both, and only FINAL differs.
;
; Each architectural core owns a 512-byte RAM context:
;   +0x000  H0..H7                    (8 qwords)
;   +0x040  message length, low/high  (2 qwords, bits)
;   +0x050  partial-block offset      (qword, 0..127)
;   +0x058  active marker             (qword: 0, 1 SHA-512, 2 SHA-384)
;   +0x080  partial/data block        (128 bytes)
;   +0x100  reserved/scrubbed         (128 bytes)
;   +0x180  staged digest             (64 bytes)
;   +0x1C0  reserved                  (64 bytes)
;
; Caller memory is copied while the normal R16..R19 runtime values are
; installed.  _sha512_engine is the only routine that exposes mode-2 state
; in those registers.  It masks interrupts only for that bounded engine
; window, preserves the caller's exact IE value and ACC0..ACC3/TSRC0 state,
; and does not call or SEP while H4..H7 are live.
;
; SHA.INIT acquires the micro-cluster transaction and SHA.RELEASE is the sole
; ownership release.  FINAL only computes, leaving DOUT and cleanup protected.

; Erase all 16 per-core contexts.  Called during every primary-core boot so
; warm-reset RAM cannot retain a partial message, digest, or staged output.
sha512_wipe_all_contexts:
    ldi64 r7, sha512_contexts
    ldi64 r12, 1024                    ; 16 * 512 / 8 qwords
    ldi r1, 0
.sha512_wipe_all_loop:
    str r7, r1
    addi r7, 8
    dec r12
    cmpi r12, 0
    brne .sha512_wipe_all_loop
    ret.l

; Resolve this core's private context into R10.
; Clobbers R0.
_sha512_context:
    csrr r0, 0x20                      ; COREID
    andi r0, 0x0F                      ; architectural cores are 0..15
    lsli r0, 9                         ; * 512
    ldi64 r10, sha512_contexts
    add r10, r0
    ret.l

; Wipe the 512-byte context at R10.
; Clobbers R0, R7, R12.
_sha512_wipe_context:
    mov r7, r10
    ldi r0, 0
    ldi r12, 64
.sha512_wipe_context_loop:
    str r7, r0
    addi r7, 8
    dec r12
    cmpi r12, 0
    brne .sha512_wipe_context_loop
    ret.l

; Run one bounded SHA-512 engine transaction.
;   R10 = per-core context
;   R13 = 0 INIT, 1 COMPRESS full data block, 2 FINAL into stage, 3 CLEAR,
;         4 INIT for SHA-384
; Clobbers low scratch registers.  Preserves exact R16..R19, caller
; ACC0..ACC3, TSRC0, and interrupt-enable state.
_sha512_engine:
    ; Snapshot and mask IE before the first SHA.INIT can acquire ownership or
    ; replace the runtime's NEXT/EXIT/TX registers with H4..H7.
    csrr r0, 0x09
    subi r15, 8
    str r15, r0                       ; saved IE
    di

    subi r15, 8
    str r15, r16
    subi r15, 8
    str r15, r17
    subi r15, 8
    str r15, r18
    subi r15, 8
    str r15, r19

    csrr r0, 0x19
    subi r15, 8
    str r15, r0                       ; outer ACC0
    csrr r0, 0x1A
    subi r15, 8
    str r15, r0                       ; outer ACC1
    csrr r0, 0x1B
    subi r15, 8
    str r15, r0                       ; outer ACC2
    csrr r0, 0x1C
    subi r15, 8
    str r15, r0                       ; outer ACC3
    csrr r0, 0x16
    subi r15, 8
    str r15, r0                       ; outer TSRC0

    cmpi r13, 0
    lbreq .sha512_engine_init
    cmpi r13, 4
    lbreq .sha512_engine_init384
    cmpi r13, 3
    lbreq .sha512_engine_clear

    ; COMPRESS and FINAL: acquire with INIT, then restore the complete saved
    ; digest and length before using the trusted per-core data block.
    sha.init 2
    mov r7, r10
    ldn r0, r7
    csrw 0x19, r0
    addi r7, 8
    ldn r0, r7
    csrw 0x1A, r0
    addi r7, 8
    ldn r0, r7
    csrw 0x1B, r0
    addi r7, 8
    ldn r0, r7
    csrw 0x1C, r0
    addi r7, 8
    ldn r16, r7
    addi r7, 8
    ldn r17, r7
    addi r7, 8
    ldn r18, r7
    addi r7, 8
    ldn r19, r7
    addi r7, 8
    ldn r0, r7
    csrw 0x83, r0                     ; message length low
    addi r7, 8
    ldn r0, r7
    csrw 0x84, r0                     ; message length high

    mov r7, r10
    ldi r1, 128
    add r7, r1
    csrw 0x16, r7                     ; TSRC0 = trusted data block

    cmpi r13, 1
    breq .sha512_engine_compress

    ; FINAL: restore the partial-block offset, finalize, then stage
    ; all eight digest words before any caller destination is touched.
    mov r7, r10
    addi r7, 80
    ldn r0, r7
    sha.final

    mov r12, r10
    ldi r0, 3
    lsli r0, 7                        ; 384-byte stage offset
    add r12, r0
    ldi r1, 0
.sha512_stage_word_loop:
    sha.dout r7, r1                   ; digest only enters a low scratch reg
    mov r0, r12
    addi r0, 7
    ldi r9, 8
.sha512_stage_byte_loop:
    st.b r0, r7                       ; low byte goes to end of BE word
    lsri r7, 8
    dec r0
    dec r9
    cmpi r9, 0
    brne .sha512_stage_byte_loop
    addi r12, 8
    addi r1, 1
    cmpi r1, 8
    brcc .sha512_stage_word_loop
    lbr .sha512_engine_cleanup

.sha512_engine_compress:
    ldi r0, 0                         ; full block starts at offset zero
    sha.round

    ; Persist all eight updated words before releasing the engine.
    mov r7, r10
    csrr r0, 0x19
    str r7, r0
    addi r7, 8
    csrr r0, 0x1A
    str r7, r0
    addi r7, 8
    csrr r0, 0x1B
    str r7, r0
    addi r7, 8
    csrr r0, 0x1C
    str r7, r0
    addi r7, 8
    str r7, r16
    addi r7, 8
    str r7, r17
    addi r7, 8
    str r7, r18
    addi r7, 8
    str r7, r19
    mov r7, r10
    addi r7, 80
    ldi r0, 0
    str r7, r0                        ; partial offset = 0
    lbr .sha512_engine_cleanup

.sha512_engine_init384:
    sha.init 1
    ldi r1, 2                         ; active marker: SHA-384
    br .sha512_engine_snapshot

.sha512_engine_init:
    sha.init 2
    ldi r1, 1                         ; active marker: SHA-512

.sha512_engine_snapshot:
    ; Snapshot the complete IV state.  The context was zeroed by INIT's
    ; caller, so its 128-byte data block and length begin canonical.
    mov r7, r10
    csrr r0, 0x19
    str r7, r0
    addi r7, 8
    csrr r0, 0x1A
    str r7, r0
    addi r7, 8
    csrr r0, 0x1B
    str r7, r0
    addi r7, 8
    csrr r0, 0x1C
    str r7, r0
    addi r7, 8
    str r7, r16
    addi r7, 8
    str r7, r17
    addi r7, 8
    str r7, r18
    addi r7, 8
    str r7, r19
    addi r7, 8
    csrr r0, 0x83
    str r7, r0
    addi r7, 8
    csrr r0, 0x84
    str r7, r0
    addi r7, 8
    ldi r0, 0
    str r7, r0                        ; partial offset
    addi r7, 8
    str r7, r1                        ; active marker
    lbr .sha512_engine_cleanup

.sha512_engine_clear:
    ; CLEAR acquires even for an inactive/idempotent abort.  The common
    ; cleanup path scrubs and then releases ownership.
    sha.init 2
    ldi r0, 0
    lbr .sha512_engine_cleanup

.sha512_engine_cleanup:
    ; Remove all SHA-512 material from the visible engine before restoring
    ; the caller's independent Field/crypto accumulator transaction.
    ldi r0, 0
    csrw 0x19, r0
    csrw 0x1A, r0
    csrw 0x1B, r0
    csrw 0x1C, r0
    csrw 0x82, r0
    csrw 0x83, r0
    csrw 0x84, r0
    csrw 0x16, r0
    mov r16, r0
    mov r17, r0
    mov r18, r0
    mov r19, r0

    ; Restore outer TSRC0/ACC state, scrubbing every return-stack snapshot as
    ; it is consumed.
    ldn r0, r15
    csrw 0x16, r0
    ldi r7, 0
    str r15, r7
    addi r15, 8
    ldn r0, r15
    csrw 0x1C, r0
    str r15, r7
    addi r15, 8
    ldn r0, r15
    csrw 0x1B, r0
    str r15, r7
    addi r15, 8
    ldn r0, r15
    csrw 0x1A, r0
    str r15, r7
    addi r15, 8
    ldn r0, r15
    csrw 0x19, r0
    str r15, r7
    addi r15, 8

    ldn r19, r15
    str r15, r7
    addi r15, 8
    ldn r18, r15
    str r15, r7
    addi r15, 8
    ldn r17, r15
    str r15, r7
    addi r15, 8
    ldn r16, r15
    str r15, r7
    addi r15, 8
    ldn r1, r15                       ; exact prior IE value
    str r15, r7
    addi r15, 8

    ; Ownership remains held through DOUT, scrub, and exact outer-state
    ; restoration.  RELEASE is ownership-only and is the final shared-engine
    ; instruction before the caller's IE state is restored.
    ldi r0, 0
    sha.release
    csrw 0x09, r1
    ret.l

; Return R0 as a Forth status cell.
_sha512_return_status:
    subi r14, 8
    str r14, r0
    ret.l

; Abort the context at R10 without publishing a public status.  This helper
; is used by every checked failure path and by idempotent CLEAR.
_sha512_abort:
    ldi64 r11, _sha512_wipe_context
    call.l r11
    ldi r13, 3
    ldi64 r11, _sha512_engine
    call.l r11
    ldi64 r11, _sha512_wipe_context
    call.l r11
    ret.l

; SHA512-INIT ( -- status )
w_sha512_init:
    ldi r13, 0
    lbr _sha512_init_variant

; SHA384-INIT ( -- status )
w_sha384_init:
    ldi r13, 4

; Start a fresh transaction with engine command R13: 0 SHA-512, 4 SHA-384.
_sha512_init_variant:
    ldi64 r11, _sha512_context
    call.l r11
    ldi64 r11, _sha512_wipe_context
    call.l r11
    ldi64 r11, _sha512_engine
    call.l r11
    ldi r0, 0
    lbr _sha512_return_status

; SHA512-UPDATE ( addr len -- status )
; Status: 0 OK, 1 STATE, 2 RANGE, 3 CONTEXT-ALIAS, 4 LENGTH-OVERFLOW.
; Every failure aborts and wipes the current context.
w_sha512_update:
    ldn r12, r14                       ; complete caller length
    addi r14, 8
    ldn r9, r14                        ; caller source
    addi r14, 8

    ; INIT is required even for a zero-length update.  Either digest's
    ; transaction is updated alike.
    ldi64 r11, _sha512_context
    call.l r11
    mov r7, r10
    addi r7, 88
    ldn r0, r7
    cmpi r0, 1
    breq .sha512_update_active
    cmpi r0, 2
    lbrne .sha512_update_state_fail
.sha512_update_active:

    ; The partial offset is bounded and must agree exactly with the
    ; byte-aligned low bit length before even an empty update can succeed.
    mov r7, r10
    addi r7, 80
    ldn r0, r7
    cmpi r0, 128
    brcc .sha512_update_offset_ok
    lbr .sha512_update_state_fail
.sha512_update_offset_ok:
    mov r7, r10
    addi r7, 64
    ldn r1, r7
    mov r13, r1
    andi r13, 7
    cmpi r13, 0
    lbrne .sha512_update_state_fail
    ldi r7, 3
    shr r1, r7
    andi r1, 127
    cmp r0, r1
    lbrne .sha512_update_state_fail

    cmpi r12, 0
    lbreq .sha512_update_ok

    ; Accept only one complete physical window and reject both SHA-2 arenas.
    ; The helper preserves this context pointer and the caller length.
    ldi64 r11, _sha2_span_status
    call.l r11
    cmpi r0, 2
    lbreq .sha512_update_range_fail
    cmpi r0, 3
    lbreq .sha512_update_alias_fail

    ; Preflight the complete 128-bit bit-length addition before copying or
    ; changing any context byte.  delta = len * 8 as (delta_hi, delta_lo).
    mov r13, r12
    ldi r1, 61
    shr r13, r1                        ; delta high
    mov r7, r12
    lsli r7, 3                         ; delta low
    mov r11, r10
    addi r11, 64
    ldn r0, r11                        ; old low
    mov r1, r0
    add r7, r0                         ; candidate low
    cmp r7, r1
    brcc .sha512_update_length_with_carry

.sha512_update_length_no_carry:
    addi r11, 8
    ldn r0, r11                        ; old high
    mov r1, r0
    add r0, r13                        ; candidate high
    cmp r0, r1
    lbrcc .sha512_update_length_fail
    br .sha512_update_length_store

.sha512_update_length_with_carry:
    addi r11, 8
    ldn r0, r11                        ; old high
    mov r1, r0
    add r0, r13
    cmp r0, r1
    lbrcc .sha512_update_length_fail
    mov r1, r0
    inc r0
    cmp r0, r1
    lbrcc .sha512_update_length_fail

.sha512_update_length_store:
    str r11, r0                        ; new high
    subi r11, 8
    str r11, r7                        ; new low

.sha512_update_chunk:
    ; chunk = min(remaining, 128 - partial_offset)
    mov r7, r10
    addi r7, 80
    ldn r0, r7
    ldi r1, 128
    sub r1, r0
    cmp r12, r1
    brcc .sha512_update_use_remaining
    mov r13, r1
    br .sha512_update_have_chunk
.sha512_update_use_remaining:
    mov r13, r12
.sha512_update_have_chunk:
    ; Caller access happens only while the normal runtime register set and
    ; caller IE state are installed.
    mov r7, r10
    ldi r1, 128
    add r7, r1
    add r7, r0
    mov r1, r13
.sha512_update_copy_loop:
    ld.b r0, r9
    st.b r7, r0
    inc r9
    inc r7
    dec r1
    cmpi r1, 0
    brne .sha512_update_copy_loop
    sub r12, r13

    mov r7, r10
    addi r7, 80
    ldn r0, r7
    add r0, r13
    str r7, r0
    ldi r1, 128
    cmp r0, r1
    lbrne .sha512_update_after_compress

    ; Preserve the caller loop state across the bounded engine window.
    subi r15, 8
    str r15, r9
    subi r15, 8
    str r15, r12
    ldi r13, 1
    ldi64 r11, _sha512_engine
    call.l r11
    ldn r12, r15
    ldi r0, 0
    str r15, r0
    addi r15, 8
    ldn r9, r15
    str r15, r0
    addi r15, 8

    ; The compressed block is no longer persistent state.
    mov r7, r10
    ldi r1, 128
    add r7, r1
    ldi r1, 16
.sha512_update_data_wipe_loop:
    str r7, r0
    addi r7, 8
    dec r1
    cmpi r1, 0
    brne .sha512_update_data_wipe_loop

.sha512_update_after_compress:
    cmpi r12, 0
    lbrne .sha512_update_chunk
.sha512_update_ok:
    ldi r0, 0
    lbr _sha512_return_status

.sha512_update_state_fail:
    ldi64 r11, _sha512_abort
    call.l r11
    ldi r0, 1
    lbr _sha512_return_status
.sha512_update_range_fail:
    ldi64 r11, _sha512_context
    call.l r11
    ldi64 r11, _sha512_abort
    call.l r11
    ldi r0, 2
    lbr _sha512_return_status
.sha512_update_alias_fail:
    ldi64 r11, _sha512_abort
    call.l r11
    ldi r0, 3
    lbr _sha512_return_status
.sha512_update_length_fail:
    ldi64 r11, _sha512_abort
    call.l r11
    ldi r0, 4
    lbr _sha512_return_status

; SHA512-FINAL ( dst -- status )
; Failure never writes a non-context destination and always aborts/wipes.
w_sha512_final:
    ldi r13, 1
    lbr _sha512_final_variant

; SHA384-FINAL ( dst -- status )
; As SHA512-FINAL, for a SHA384-INIT transaction, publishing 48 bytes.
w_sha384_final:
    ldi r13, 2

; Finish the transaction whose active marker must be R13: 1 publishes the
; 64-byte SHA-512 digest, 2 the 48-byte SHA-384 digest.  Either FINAL on
; the other's transaction is a STATE failure.
_sha512_final_variant:
    ldn r9, r14
    addi r14, 8
    ldi64 r11, _sha512_context
    call.l r11
    mov r7, r10
    addi r7, 88
    ldn r0, r7
    cmp r0, r13
    lbrne .sha512_final_state_fail
    ldi r12, 64                        ; digest bytes
    cmpi r13, 1
    breq .sha512_final_digest_bytes
    ldi r12, 48
.sha512_final_digest_bytes:

    ; Reject forged or internally inconsistent private state before any
    ; destination qualification or mode-2 engine work.
    mov r7, r10
    addi r7, 80
    ldn r0, r7
    cmpi r0, 128
    brcc .sha512_final_offset_ok
    lbr .sha512_final_state_fail
.sha512_final_offset_ok:
    mov r7, r10
    addi r7, 64
    ldn r1, r7
    mov r13, r1
    andi r13, 7
    cmpi r13, 0
    lbrne .sha512_final_state_fail
    ldi r7, 3
    shr r1, r7
    andi r1, 127
    cmp r0, r1
    lbrne .sha512_final_state_fail

    ; Validate the complete digest output and reject both SHA-2 arenas
    ; before mode 2.
    ldi64 r11, _sha2_span_status
    call.l r11
    cmpi r0, 2
    lbreq .sha512_final_range_fail
    cmpi r0, 3
    lbreq .sha512_final_alias_fail

    subi r15, 8
    str r15, r9
    subi r15, 8
    str r15, r12
    ldi r13, 2
    ldi64 r11, _sha512_engine
    call.l r11
    ldn r12, r15
    ldi r0, 0
    str r15, r0
    addi r15, 8
    ldn r9, r15
    str r15, r0
    addi r15, 8

    ; Publish only after runtime state is restored and SHA ownership
    ; released: the stage's first 64 bytes, or SHA-384's first 48.
    mov r7, r10
    ldi r1, 3
    lsli r1, 7
    add r7, r1
.sha512_final_publish_loop:
    ld.b r0, r7
    st.b r9, r0
    inc r7
    inc r9
    dec r12
    cmpi r12, 0
    brne .sha512_final_publish_loop
    ldi64 r11, _sha512_wipe_context
    call.l r11
    ldi r0, 0
    lbr _sha512_return_status

.sha512_final_state_fail:
    ldi64 r11, _sha512_abort
    call.l r11
    ldi r0, 1
    lbr _sha512_return_status
.sha512_final_range_fail:
    ldi64 r11, _sha512_context
    call.l r11
    ldi64 r11, _sha512_abort
    call.l r11
    ldi r0, 2
    lbr _sha512_return_status
.sha512_final_alias_fail:
    ldi64 r11, _sha512_abort
    call.l r11
    ldi r0, 3
    lbr _sha512_return_status

; SHA512-CLEAR ( -- status )
; Idempotent explicit abort; never leaves a cluster SHA owner.
w_sha512_clear:
    ldi64 r11, _sha512_context
    call.l r11
    ldi64 r11, _sha512_abort
    call.l r11
    ldi r0, 0
    lbr _sha512_return_status

; =====================================================================
;  True Random Number Generator (TRNG)
; =====================================================================
; TRNG base = 0xFFFF_FF00_0000_0800
;   RAND8    +0x00 (R)  read 1 random byte
;   RAND64   +0x08 (R)  read 8 random bytes (64-bit LE)
;   STATUS   +0x10 (R)  bit 0 USABLE; all other bits zero
;   SEED     +0x18 (W)  supplement unread/future bytes while usable
; RAND8/RAND64 raise a bus fault when USABLE is clear.  SEED writes are
; ignored while unusable and cannot recover a latched health failure.

; RANDOM ( -- u )  Push a 64-bit hardware random number.
w_random:
    ldi64 r11, 0xFFFF_FF00_0000_0808  ; TRNG_RAND64
    ldi r0, 0
    ldi r12, 0
.random_loop:
    mov r1, r11
    add r1, r12
    ld.b r1, r1
    mov r7, r12
    ldi r9, 3
    shl r7, r9              ; byte_index * 8
    shl r1, r7
    or r0, r1
    addi r12, 1
    cmpi r12, 8
    brcc .random_loop
    subi r14, 8
    str r14, r0
    ret.l

; RANDOM8 ( -- b )  Push a single random byte.
w_random8:
    ldi64 r11, 0xFFFF_FF00_0000_0800  ; TRNG_RAND8
    ld.b r0, r11
    subi r14, 8
    str r14, r0
    ret.l

; SEED-RNG ( u -- )  Mix a 64-bit value into the TRNG entropy pool.
w_seed_rng:
    ldn r0, r14
    addi r14, 8
    ldi64 r11, 0xFFFF_FF00_0000_0818  ; TRNG_SEED
    ; Write 8 bytes little-endian
    ldi r12, 0
.seed_rng_loop:
    mov r7, r0
    ldi r9, 0xFF
    and r7, r9
    mov r9, r11
    add r9, r12
    st.b r9, r7
    lsri r0, 8
    addi r12, 1
    cmpi r12, 8
    brcc .seed_rng_loop
    ret.l

; Validate a complete caller-managed span before an operation reads or writes
; any named byte.
;   R9  = first byte
;   R10 = byte count
;   Returns R0 = 0 OK, 2 RANGE, or 3 PROTECTED.
;   Preserves R9, R10, and the exact return-stack depth/content.
;
; Nonempty spans must be non-null, nonnegative, nonwrapping, and wholly
; contained in one physical Bank 0, external, HBW, or VRAM window.  Bank 0
; additionally admits only the caller-manageable interval beginning after
; the topology-sized private kernel arena and ending before the result cell
; the public status word will publish.
; This is a protection boundary, not an allocation-ownership proof.  It
; excludes the static BIOS image, all private BIOS arenas, and the live data
; and return stacks.  Empty spans ignore their unused address, including the
; canonical null empty span (0,0).
_caller_span_status:
    cmpi r10, 0
    lbrmi .caller_span_range
    cmpi r10, 0
    breq .caller_span_ok
    cmpi r9, 0
    lbrmi .caller_span_range
    cmpi r9, 0
    breq .caller_span_range

    ; The generic helper validates all advertised physical windows and
    ; rejects address wrap.  Its private 5/6 results are both public RANGE.
    ldi64 r11, disk_dma_span_status
    call.l r11
    cmpi r0, 0
    brne .caller_span_range

    ; External, HBW, and VRAM spans need no Bank 0 ownership check.
    cmp r9, r2
    brcs .caller_span_nonbank0

    ; Bank 0 bytes below the boot-computed kernel-data end contain the static
    ; BIOS footprint or topology-sized private CRC ownership records.
    ldi64 r11, var_kernel_data_end
    ldn r11, r11
    cmp r9, r11
    brcc .caller_span_protected

    ; R14 is the caller's pre-invocation DSP after the two arguments were
    ; popped.  The returned status occupies [R14-8,R14), so require the
    ; destination's exclusive end to be no greater than R14-8.
    mov r7, r9
    add r7, r10
    mov r1, r14
    subi r1, 8
    cmp r7, r1
    breq .caller_span_ok
    brcc .caller_span_ok
    lbr .caller_span_protected

.caller_span_nonbank0:
.caller_span_ok:
    ldi r0, 0
    ret.l
.caller_span_range:
    ldi r0, 2
    ret.l
.caller_span_protected:
    ldi r0, 3
    ret.l

; CALLER-SPAN-STATUS ( addr len -- status )
; Pure protocol-neutral qualification of one complete caller-managed span.
; The same conservative geometry is suitable before either reading or
; writing ordinary caller memory.  It does not establish allocation
; ownership, mutability, initialization, lifetime, or inter-caller aliasing.
w_caller_span_status:
    ldn r10, r14
    addi r14, 8
    ldn r9, r14
    addi r14, 8
    ldi64 r11, _caller_span_status
    call.l r11
    subi r14, 8
    str r14, r0
    ret.l

; Erase the complete already-qualified destination at R9/R10.
; This helper is used only after at least one entropy byte was published.
; It clobbers R1, R7, R12, and R13 while preserving the span arguments.
_entropy_fill_wipe:
    mov r7, r9
    mov r13, r10
    ldi r1, 0
.entropy_fill_wipe_loop:
    st.b r7, r1
    inc r7
    dec r13
    cmpi r13, 0
    brne .entropy_fill_wipe_loop
    ret.l

; ENTROPY-FILL ( addr len -- status )
; Checked hardware-entropy publication.
;   0 OK, 1 UNAVAILABLE, 2 RANGE, 3 PROTECTED.
;
; The complete destination is qualified before any write.  STATUS must be
; exactly 1 immediately before every RAND8 read and once more after the final
; byte.  Detected unavailability after publication starts wipes the complete
; admitted destination.  A zero-length call is an unconditional no-op.
;
; There is intentionally no caller-spanning BIOS state.  The private RAND8
; instruction has one PC-scoped bus-fault recovery point, so a health loss in
; the interval after the STATUS read is converted to UNAVAILABLE and rejoins
; the same complete-span wipe path.  Every unrelated bus fault remains
; diagnostic.  Native health transitions caused by a successful RAND8 are
; observable by the following STATUS check and take the same checked path.
w_entropy_fill:
    ldn r10, r14
    addi r14, 8
    ldn r9, r14
    addi r14, 8

    ldi64 r11, _caller_span_status
    call.l r11
    cmpi r0, 0
    lbrne .entropy_fill_return_status
    cmpi r10, 0
    breq .entropy_fill_ok

    ldi r12, 0
.entropy_fill_loop:
    ; USABLE is an exact one-bit contract, not a permissive bit mask.
_entropy_fill_status_address:
    ldi64 r11, 0xFFFF_FF00_0000_0810
    ld.b r1, r11
    cmpi r1, 1
    brne .entropy_fill_unavailable

_entropy_fill_rand8_address:
    ldi64 r11, 0xFFFF_FF00_0000_0800
    ldi r0, 0
    ld.b r1, r11
.entropy_fill_rand8_return:
    cmpi r0, 0
    brne .entropy_fill_unavailable
    mov r7, r9
    add r7, r12
    st.b r7, r1
    inc r12
    cmp r12, r10
    brne .entropy_fill_loop

    ; A health loss triggered by the last successful byte must invalidate the
    ; whole result rather than escape as apparently successful entropy.
    ldi64 r11, 0xFFFF_FF00_0000_0810
    ld.b r1, r11
    cmpi r1, 1
    brne .entropy_fill_unavailable

.entropy_fill_ok:
    ldi r0, 0
    lbr .entropy_fill_return_status

.entropy_fill_unavailable:
    cmpi r12, 0
    breq .entropy_fill_unavailable_before_start
    ldi64 r11, _entropy_fill_wipe
    call.l r11
.entropy_fill_unavailable_before_start:
    ldi r0, 1

.entropy_fill_return_status:
    subi r14, 8
    str r14, r0
    ret.l

; ENTROPY-READY? ( -- flag )
; Report the checked source state without exposing TRNG MMIO to callers.
; True is the canonical Forth -1 and is returned only for exact STATUS=1;
; reserved/noncanonical status values fail closed to false.
w_entropy_ready:
    ldi64 r11, 0xFFFF_FF00_0000_0810
    ld.b r1, r11
    ldi r0, 0
    cmpi r1, 1
    brne .entropy_ready_return
    ldi64 r0, 0xFFFFFFFFFFFFFFFF
.entropy_ready_return:
    subi r14, 8
    str r14, r0
    ret.l

; =====================================================================
;  X25519 — Elliptic Curve Diffie-Hellman (RFC 7748)
; =====================================================================
; ISA-based via EXT.CRYPTO gf.x25519 (sub-op 0x2D).
;   Scalar → ACC0-ACC3, Point → M[TSRC0], Result → ACC0-ACC3.
;   Synchronous — no polling needed.

; X25519-SCALAR! ( addr -- )  Load 32-byte scalar into ACC0-ACC3.
w_x25519_scalar_store:
    ldn r10, r14
    addi r14, 8
    ldi64 r11, _gf_load_acc
    call.l r11
    ret.l

; X25519-POINT! ( addr -- )  Set operand B address (TSRC0).
w_x25519_point_store:
    ldn r0, r14
    addi r14, 8
    csrw 0x16, r0            ; TSRC0 = point addr
    ret.l

; X25519-GO ( -- )  Execute gf.x25519 (synchronous).
w_x25519_go:
    gf.x25519
    ret.l

; X25519-STATUS@ ( -- n )  Always 2 (done) — ISA is synchronous.
w_x25519_status:
    subi r14, 8
    ldi r0, 2
    str r14, r0
    ret.l

; X25519-RESULT@ ( addr -- )  Store ACC0-ACC3 to 32 bytes at addr.
w_x25519_result_fetch:
    ldn r10, r14
    addi r14, 8
    ldi64 r11, _gf_store_acc
    call.l r11
    ret.l

; X25519-WAIT ( -- )  No-op — ISA is synchronous.
w_x25519_wait:
    ret.l

; =====================================================================
;  Field ALU — ISA instructions (EXT.CRYPTO FB 20-2D)
; =====================================================================
; Field arithmetic is now per-core via ISA instructions.
; State lives in tile accumulators (ACC0-ACC3, 256-bit LE) and CSRs:
;   CSR 0x85 = GF_PRIME_SEL (0=Curve25519, 1=secp256k1, 2=P-256, 3=custom)
;   CSR 0x16 = TSRC0  (operand B address, 32 bytes)
;   CSR 0x18 = TDST   (result_hi address for raw multiply)
;
; Operand A  → ACC0-ACC3 (loaded by _gf_load_acc / GF-A!)
; Operand B  → 32 bytes at M[TSRC0]
; Result     → ACC0-ACC3 (stored by _gf_store_acc / GF-R@)
; Result_hi  → 32 bytes at M[TDST] (gf.mulr / gf.macr only)

; Internal: load 32 bytes from [r10] into ACC0-ACC3 (little-endian).
; Clobbers: r0.  Advances r10 by 24 (points at last 8-byte chunk base).
_gf_load_acc:
    ldn r0, r10
    csrw 0x19, r0           ; ACC0 = bytes [0..7]
    addi r10, 8
    ldn r0, r10
    csrw 0x1A, r0           ; ACC1 = bytes [8..15]
    addi r10, 8
    ldn r0, r10
    csrw 0x1B, r0           ; ACC2 = bytes [16..23]
    addi r10, 8
    ldn r0, r10
    csrw 0x1C, r0           ; ACC3 = bytes [24..31]
    ret.l

; Internal: store ACC0-ACC3 to 32 bytes at [r10] (little-endian).
; Clobbers: r0.  Advances r10 by 24.
_gf_store_acc:
    csrr r0, 0x19
    str r10, r0             ; bytes [0..7]  = ACC0
    addi r10, 8
    csrr r0, 0x1A
    str r10, r0             ; bytes [8..15]  = ACC1
    addi r10, 8
    csrr r0, 0x1B
    str r10, r0             ; bytes [16..23] = ACC2
    addi r10, 8
    csrr r0, 0x1C
    str r10, r0             ; bytes [24..31] = ACC3
    ret.l

; GF-A! ( addr -- )  Load 32 bytes from addr into ACC0-ACC3.
w_gf_a_store:
    ldn r10, r14
    addi r14, 8
    ldi64 r11, _gf_load_acc
    call.l r11
    ret.l

; GF-R@ ( addr -- )  Store ACC0-ACC3 into 32 bytes at addr.
w_gf_r_fetch:
    ldn r10, r14
    addi r14, 8
    ldi64 r11, _gf_store_acc
    call.l r11
    ret.l

; GF-PRIME ( n -- )  Set prime: 0=25519, 1=secp256k1, 2=P-256, 3=custom.
w_gf_prime:
    ldn r0, r14
    addi r14, 8
    csrw 0x85, r0           ; CSR_GF_PRIME_SEL
    ret.l

; LOAD-PRIME ( p-addr pinv-addr -- )  Latch custom prime + Montgomery p_inv.
w_load_prime_isa:
    ldn r7, r14              ; r7 = pinv addr
    addi r14, 8
    ldn r10, r14             ; r10 = p addr
    addi r14, 8
    ldi64 r11, _gf_load_acc
    call.l r11               ; ACC = p  (clobbers r0, r10)
    csrw 0x16, r7            ; TSRC0 = pinv
    gf.ldprime               ; custom_p ← ACC, p_inv ← M[TSRC0]
    ret.l

; --- Binary field ops: ( a b r -- ) ---
; Pattern: load a→ACC, TSRC0=b, execute, store ACC→r.
; NOTE: CSR instructions only encode 3 register bits → use r0-r7 only.
;       Safe scratch for CSR: r0, r1, r7.  r2=ram_size, r3=PC, r4-r6=reserved.

; FADD ( a b r -- )  (a + b) mod p
w_fadd:
    ldn r1, r14              ; r1 = result addr
    addi r14, 8
    ldn r7, r14              ; r7 = b addr  (CSR-safe scratch)
    addi r14, 8
    ldn r10, r14             ; r10 = a addr
    addi r14, 8
    ldi64 r11, _gf_load_acc
    call.l r11               ; ACC = a  (clobbers r0, r10)
    csrw 0x16, r7            ; TSRC0 = b
    gf.add
    mov r10, r1
    ldi64 r11, _gf_store_acc
    call.l r11               ; [r] = ACC
    ret.l

; FSUB ( a b r -- )  (a - b) mod p
w_fsub:
    ldn r1, r14
    addi r14, 8
    ldn r7, r14
    addi r14, 8
    ldn r10, r14
    addi r14, 8
    ldi64 r11, _gf_load_acc
    call.l r11
    csrw 0x16, r7
    gf.sub
    mov r10, r1
    ldi64 r11, _gf_store_acc
    call.l r11
    ret.l

; FMUL ( a b r -- )  (a * b) mod p
w_fmul:
    ldn r1, r14
    addi r14, 8
    ldn r7, r14
    addi r14, 8
    ldn r10, r14
    addi r14, 8
    ldi64 r11, _gf_load_acc
    call.l r11
    csrw 0x16, r7
    gf.mul
    mov r10, r1
    ldi64 r11, _gf_store_acc
    call.l r11
    ret.l

; --- Unary field ops: ( a r -- ) ---

; FSQR ( a r -- )  a^2 mod p
w_fsqr:
    ldn r1, r14              ; r1 = result addr
    addi r14, 8
    ldn r10, r14             ; r10 = a addr
    addi r14, 8
    ldi64 r11, _gf_load_acc
    call.l r11               ; ACC = a
    gf.sqr
    mov r10, r1
    ldi64 r11, _gf_store_acc
    call.l r11
    ret.l

; FINV ( a r -- )  a^(p-2) mod p  (Fermat inversion)
w_finv:
    ldn r1, r14
    addi r14, 8
    ldn r10, r14
    addi r14, 8
    ldi64 r11, _gf_load_acc
    call.l r11
    gf.inv
    mov r10, r1
    ldi64 r11, _gf_store_acc
    call.l r11
    ret.l

; FPOW ( base exp r -- )  base^exp mod p
w_fpow:
    ldn r1, r14              ; r1 = result addr
    addi r14, 8
    ldn r7, r14              ; r7 = exp addr
    addi r14, 8
    ldn r10, r14             ; r10 = base addr
    addi r14, 8
    ldi64 r11, _gf_load_acc
    call.l r11               ; ACC = base
    csrw 0x16, r7            ; TSRC0 = exp
    gf.pow
    mov r10, r1
    ldi64 r11, _gf_store_acc
    call.l r11
    ret.l

; --- Raw multiply: ( a b rlo rhi -- ) ---

; FMUL-RAW ( a b rlo rhi -- )  Raw 256×256 → 512-bit product.
w_fmul_raw:
    ldn r0, r14              ; r0 = rhi addr  (use r0 for early CSR write)
    addi r14, 8
    csrw 0x18, r0            ; TDST = rhi  (set before _gf_load_acc clobbers r0)
    ldn r1, r14              ; r1 = rlo addr
    addi r14, 8
    ldn r7, r14              ; r7 = b addr
    addi r14, 8
    ldn r10, r14             ; r10 = a addr
    addi r14, 8
    ldi64 r11, _gf_load_acc
    call.l r11               ; ACC = a  (clobbers r0, r10)
    csrw 0x16, r7            ; TSRC0 = b
    gf.mulr                  ; ACC = lo, M[TDST] = hi
    mov r10, r1
    ldi64 r11, _gf_store_acc
    call.l r11               ; [rlo] = ACC
    ret.l

; FCMOV ( a cond -- )  Constant-time conditional move.
; If cond[0] != 0: ACC ← 32 bytes from a-addr.
w_fcmov:
    ldn r7, r14              ; r7 = cond addr
    addi r14, 8
    ldn r0, r14              ; r0 = a addr
    addi r14, 8
    csrw 0x16, r0            ; TSRC0 = a  (set before loading cond byte)
    ld.b r0, r7              ; r0 = cond[0]
    gf.cmov r0, r0           ; if r0 != 0: ACC ← M[TSRC0]
    ret.l

; FCEQ ( a b r -- )  Constant-time field equality test.
; result = 1 if a == b, else 0  (as 256-bit value in result buffer).
w_fceq:
    ldn r1, r14              ; r1 = result addr
    addi r14, 8
    ldn r7, r14              ; r7 = b addr
    addi r14, 8
    ldn r10, r14             ; r10 = a addr
    addi r14, 8
    ldi64 r11, _gf_load_acc
    call.l r11               ; ACC = a
    csrw 0x16, r7            ; TSRC0 = b
    gf.ceq                   ; ACC = (a == b) ? 1 : 0
    mov r10, r1
    ldi64 r11, _gf_store_acc
    call.l r11
    ret.l

; FMAC ( a b r -- )  (a*b + prev_result) mod p.
w_fmac:
    ldn r1, r14
    addi r14, 8
    ldn r7, r14
    addi r14, 8
    ldn r10, r14
    addi r14, 8
    ldi64 r11, _gf_load_acc
    call.l r11
    csrw 0x16, r7
    gf.mac
    mov r10, r1
    ldi64 r11, _gf_store_acc
    call.l r11
    ret.l

; FMUL-ADD-RAW ( a b rlo rhi -- )  Raw 512-bit multiply-accumulate.
w_fmul_add_raw:
    ldn r0, r14              ; r0 = rhi addr  (early CSR write)
    addi r14, 8
    csrw 0x18, r0            ; TDST = rhi
    ldn r1, r14              ; r1 = rlo addr
    addi r14, 8
    ldn r7, r14              ; r7 = b addr
    addi r14, 8
    ldn r10, r14             ; r10 = a addr
    addi r14, 8
    ldi64 r11, _gf_load_acc
    call.l r11               ; ACC = a  (clobbers r0, r10)
    csrw 0x16, r7            ; TSRC0 = b
    gf.macr                  ; {M[TDST],ACC} = prev_512 + ACC×M[TSRC0]
    mov r10, r1
    ldi64 r11, _gf_store_acc
    call.l r11               ; [rlo] = ACC
    ret.l

; =====================================================================
;  NTT Engine — 256-point Number Theoretic Transform accelerator
; =====================================================================
; MMIO base 0x8C0 → 0xFFFF_FF00_0000_08C0
;   +0x00 STATUS (R), +0x08 Q (RW 8B), +0x10 IDX (RW 2B),
;   +0x18 LOAD_A (W 4B auto-inc), +0x1C LOAD_B (W 4B auto-inc),
;   +0x20 RESULT (R 4B auto-inc), +0x28 CMD (W)
; CMD: bits[2:1]=op, bit[0]=go
;   0x01=NTT_FWD, 0x03=NTT_INV, 0x05=NTT_PMUL, 0x07=NTT_PADD

; NTT-SETQ ( q -- )  Write 64-bit modulus q.
w_ntt_setq:
    ldn r9, r14              ; pop q
    addi r14, 8
    ldi64 r7, 0xFFFF_FF00_0000_08C8    ; Q offset 0x08
    ldi r12, 0
.ntt_setq_loop:
    mov r11, r7
    add r11, r12
    st.b r11, r9
    ldi r0, 8
    shr r9, r0
    addi r12, 1
    cmpi r12, 8
    brcc .ntt_setq_loop
    ret.l

; NTT-IDX! ( idx -- )  Set coefficient index register.
w_ntt_idx_store:
    ldn r9, r14              ; pop idx
    addi r14, 8
    ldi64 r11, 0xFFFF_FF00_0000_08D0   ; IDX offset 0x10
    st.b r11, r9             ; low byte
    ldi r0, 8
    shr r9, r0
    addi r11, 1
    st.b r11, r9             ; high byte
    ret.l

; NTT-LOAD ( addr buf -- )  Load 256 coefficients (4B each) from addr.
;   buf=0 → LOAD_A (0x18), buf=1 → LOAD_B (0x1C).
;   Resets IDX to 0 first.
;   Uses ONLY scratch regs: R0, R1, R7, R9, R11, R12, R13.
w_ntt_load:
    ldn r1, r14              ; pop buf selector
    addi r14, 8
    ldn r9, r14              ; pop source addr
    addi r14, 8
    ; Reset IDX = 0
    ldi64 r11, 0xFFFF_FF00_0000_08D0
    ldi r0, 0
    st.b r11, r0
    addi r11, 1
    st.b r11, r0
    ; Compute target MMIO base: LOAD_A=0x08D8 or LOAD_B=0x08DC
    ldi64 r7, 0xFFFF_FF00_0000_08D8
    cmpi r1, 0
    breq .ntt_load_base_ok
    ldi64 r7, 0xFFFF_FF00_0000_08DC
.ntt_load_base_ok:
    ldi r12, 0               ; coeff counter
    ldi64 r1, 256            ; loop limit (can't fit in cmpi imm8)
.ntt_load_coeff:
    ; Byte 0
    ld.b r0, r9
    st.b r7, r0
    ; Byte 1
    mov r11, r9
    addi r11, 1
    mov r13, r7
    addi r13, 1
    ld.b r0, r11
    st.b r13, r0
    ; Byte 2
    mov r11, r9
    addi r11, 2
    mov r13, r7
    addi r13, 2
    ld.b r0, r11
    st.b r13, r0
    ; Byte 3 (triggers auto-inc on device)
    mov r11, r9
    addi r11, 3
    mov r13, r7
    addi r13, 3
    ld.b r0, r11
    st.b r13, r0
    ; Advance source, bump counter
    addi r9, 4
    addi r12, 1
    cmp r12, r1              ; r12 < 256?
    brcc .ntt_load_coeff
    ret.l

; NTT-STORE ( addr -- )  Read 256 result coefficients (4B each) to addr.
;   Resets IDX to 0 first.
;   Uses ONLY scratch regs: R0, R1, R7, R9, R11, R12, R13.
w_ntt_store:
    ldn r9, r14              ; pop dest addr
    addi r14, 8
    ; Reset IDX = 0
    ldi64 r11, 0xFFFF_FF00_0000_08D0
    ldi r0, 0
    st.b r11, r0
    addi r11, 1
    st.b r11, r0
    ldi64 r7, 0xFFFF_FF00_0000_08E0    ; RESULT offset 0x20
    ldi r12, 0               ; coeff counter
    ldi64 r1, 256            ; loop limit
.ntt_store_coeff:
    ; Byte 0
    ld.b r0, r7
    st.b r9, r0
    ; Byte 1
    mov r11, r7
    addi r11, 1
    mov r13, r9
    addi r13, 1
    ld.b r0, r11
    st.b r13, r0
    ; Byte 2
    mov r11, r7
    addi r11, 2
    mov r13, r9
    addi r13, 2
    ld.b r0, r11
    st.b r13, r0
    ; Byte 3 (triggers auto-inc on device)
    mov r11, r7
    addi r11, 3
    mov r13, r9
    addi r13, 3
    ld.b r0, r11
    st.b r13, r0
    ; Advance dest, bump counter
    addi r9, 4
    addi r12, 1
    cmp r12, r1
    brcc .ntt_store_coeff
    ret.l

; NTT-FWD ( -- )  Forward NTT on poly A.
w_ntt_fwd:
    ldi64 r11, 0xFFFF_FF00_0000_08E8   ; CMD offset 0x28
    ldi r0, 0x01             ; (0 << 1) | 1
    st.b r11, r0
    ret.l

; NTT-INV ( -- )  Inverse NTT on poly A.
w_ntt_inv:
    ldi64 r11, 0xFFFF_FF00_0000_08E8
    ldi r0, 0x03             ; (1 << 1) | 1
    st.b r11, r0
    ret.l

; NTT-PMUL ( -- )  Pointwise multiply A * B mod q.
w_ntt_pmul:
    ldi64 r11, 0xFFFF_FF00_0000_08E8
    ldi r0, 0x05             ; (2 << 1) | 1
    st.b r11, r0
    ret.l

; NTT-PADD ( -- )  Pointwise add (A + B) mod q.
w_ntt_padd:
    ldi64 r11, 0xFFFF_FF00_0000_08E8
    ldi r0, 0x07             ; (3 << 1) | 1
    st.b r11, r0
    ret.l

; NTT-STATUS@ ( -- n )  Read NTT status byte.
w_ntt_status:
    ldi64 r11, 0xFFFF_FF00_0000_08C0   ; STATUS offset 0x00
    ld.b r0, r11
    subi r14, 8
    str r14, r0
    ret.l

; NTT-WAIT ( -- )  Poll until NTT done (bit 1 set).
w_ntt_wait:
    ldi64 r11, 0xFFFF_FF00_0000_08C0
.ntt_wait_loop:
    ld.b r0, r11
    ldi r1, 2
    and r0, r1
    cmpi r0, 0
    breq .ntt_wait_loop
    ret.l

; =====================================================================
;  KEM Accelerator — ML-KEM-512 (Kyber)  MMIO 0x0900
; =====================================================================
; Register map:
;   +0x00  STATUS  (R)   0=idle, 2=done
;   +0x01  CMD     (W)   1=KEYGEN, 2=ENCAPS, 3=DECAPS
;   +0x08  BUF_SEL (W)   buffer select (resets index)
;   +0x10  DIN     (W)   byte input, auto-inc
;   +0x18  DOUT    (R)   byte output, auto-inc

; KEM-SEL! ( n -- )  Select KEM buffer.
w_kem_sel_store:
    ldn r0, r14              ; pop n
    addi r14, 8
    ldi64 r7, 0xFFFF_FF00_0000_0908
    st.b r7, r0
    ret.l

; KEM-LOAD ( addr count -- )  Write count bytes to selected buffer via DIN.
w_kem_load:
    ldn r1, r14              ; pop count
    addi r14, 8
    ldn r0, r14              ; pop addr
    addi r14, 8
    ldi64 r7, 0xFFFF_FF00_0000_0910
    xor r12, r12
.kem_load_loop:
    cmp r12, r1
    breq .kem_load_done
    ld.b r9, r0              ; read byte from memory
    st.b r7, r9              ; write to DIN
    addi r0, 1
    addi r12, 1
    br .kem_load_loop
.kem_load_done:
    ret.l

; KEM-STORE ( addr count -- )  Read count bytes from selected buffer via DOUT.
w_kem_store:
    ldn r1, r14              ; pop count
    addi r14, 8
    ldn r0, r14              ; pop addr
    addi r14, 8
    ldi64 r7, 0xFFFF_FF00_0000_0918
    xor r12, r12
.kem_store_loop:
    cmp r12, r1
    breq .kem_store_done
    ld.b r9, r7              ; read from DOUT
    st.b r0, r9              ; write to memory
    addi r0, 1
    addi r12, 1
    br .kem_store_loop
.kem_store_done:
    ret.l

; KEM-KEYGEN ( -- )  Trigger ML-KEM KeyGen.
w_kem_keygen:
    ldi64 r7, 0xFFFF_FF00_0000_0901
    ldi r0, 1
    st.b r7, r0
    ret.l

; KEM-ENCAPS ( -- )  Trigger ML-KEM Encaps.
w_kem_encaps:
    ldi64 r7, 0xFFFF_FF00_0000_0901
    ldi r0, 2
    st.b r7, r0
    ret.l

; KEM-DECAPS ( -- )  Trigger ML-KEM Decaps.
w_kem_decaps:
    ldi64 r7, 0xFFFF_FF00_0000_0901
    ldi r0, 3
    st.b r7, r0
    ret.l

; KEM-STATUS@ ( -- n )  Read KEM status register.
w_kem_status:
    ldi64 r7, 0xFFFF_FF00_0000_0900
    ld.b r0, r7
    subi r14, 8
    str r14, r0
    ret.l

; BUS-ERR@ ( -- n )  Read bus-error sticky latch (CSR 0x5A).
;   Each bit corresponds to one bus port.  Nonzero = timeout occurred.
w_bus_err_fetch:
    csrr r0, 0x5A
    subi r14, 8
    str r14, r0
    ret.l

; BUS-ERR-CLR ( mask -- )  Write-1-to-clear bus-error sticky bits.
;   e.g. -1 BUS-ERR-CLR  clears all latched errors.
w_bus_err_clr:
    ldn r0, r14
    addi r14, 8
    csrw 0x5A, r0
    ret.l

; =====================================================================
;  Memory BIST — CSR 0x60..0x63
; =====================================================================

; BIST-FULL ( -- )  start full memory BIST (March C- + checkerboard + addr-as-data)
w_bist_full:
    ldi r0, 1
    csrw 0x60, r0
    ret.l

; BIST-QUICK ( -- )  start quick memory BIST (March C- only)
w_bist_quick:
    ldi r0, 2
    csrw 0x60, r0
    ret.l

; BIST-STATUS ( -- n )  read BIST status: 0=idle 1=running 2=pass 3=fail
w_bist_status:
    csrr r0, 0x61
    subi r14, 8
    str r14, r0
    ret.l

; BIST-FAIL-ADDR ( -- n )  read first failing address
w_bist_fail_addr:
    csrr r0, 0x62
    subi r14, 8
    str r14, r0
    ret.l

; BIST-FAIL-DATA ( -- n )  read expected/actual data (packed)
w_bist_fail_data:
    csrr r0, 0x63
    subi r14, 8
    str r14, r0
    ret.l

; =====================================================================
;  Tile Datapath Self-Test — CSR 0x64..0x65
; =====================================================================

; TILE-TEST ( -- )  start tile datapath self-test
w_tile_test:
    ldi r0, 1
    csrw 0x64, r0
    ret.l

; TILE-TEST@ ( -- n )  read self-test status: 0=idle 2=pass 3=fail
w_tile_test_fetch:
    csrr r0, 0x64
    subi r14, 8
    str r14, r0
    ret.l

; TILE-DETAIL@ ( -- n )  read failed sub-test bitmask
w_tile_detail_fetch:
    csrr r0, 0x65
    subi r14, 8
    str r14, r0
    ret.l

; =====================================================================
;  Instruction Cache — CSR 0x70..0x72
; =====================================================================

; ICACHE-ON ( -- )  enable I-cache (set bit 0 of ICACHE_CTRL)
w_icache_on:
    ldi r0, 1
    csrw 0x70, r0
    ret.l

; ICACHE-OFF ( -- )  disable I-cache (clear bit 0 of ICACHE_CTRL)
w_icache_off:
    ldi r0, 0
    csrw 0x70, r0
    ret.l

; ICACHE-INV ( -- )  invalidate all I-cache lines and reset stats
w_icache_inv:
    ldi r0, 3               ; bit0=enable, bit1=invalidate-all
    csrw 0x70, r0
    ret.l

; ICACHE-HITS ( -- n )  push I-cache hit counter
w_icache_hits:
    csrr r0, 0x71
    subi r14, 8
    str r14, r0
    ret.l

; ICACHE-MISSES ( -- n )  push I-cache miss counter
w_icache_misses:
    csrr r0, 0x72
    subi r14, 8
    str r14, r0
    ret.l

; CORE-STATUS ( core -- n )  read worker XT slot for core (0 = idle)
w_core_status:
    ldn r0, r14                         ; core ID
    ldi r1, 3
    shl r0, r1                          ; core_id * 8
    ldi64 r11, worker_xt_table
    add r11, r0
    ldn r0, r11                         ; worker_xt[core_id]
    str r14, r0                         ; replace TOS
    ret.l

; =====================================================================
;  Micro-Cluster — SysInfo CLUSTER_EN + CSR barrier + scratchpad
; =====================================================================

; CLUSTER-EN! ( mask -- )  set cluster enable mask (SysInfo offset 0x18)
w_cluster_en_store:
    ldn r0, r14                         ; R0 = mask
    addi r14, 8
    ldi64 r11, 0xFFFF_FF00_0000_0318    ; SysInfo + 0x18 = CLUSTER_EN
    str r11, r0
    ret.l

; CLUSTER-EN@ ( -- mask )  read cluster enable mask
w_cluster_en_fetch:
    ldi64 r11, 0xFFFF_FF00_0000_0318    ; SysInfo + 0x18 = CLUSTER_EN
    ldn r0, r11
    subi r14, 8
    str r14, r0
    ret.l

; BARRIER-ARRIVE ( -- )  signal barrier arrival for this core (CSR 0x74)
w_barrier_arrive:
    ldi r0, 1
    csrw 0x74, r0
    ret.l

; BARRIER-STATUS ( -- n )  read barrier status: bit8=done, [N-1:0]=arrive mask
w_barrier_status:
    csrr r0, 0x75
    subi r14, 8
    str r14, r0
    ret.l

; SPAD ( -- addr )  push cluster scratchpad base address sentinel
w_spad:
    ldi64 r0, 0xFFFF_FE00_0000_0000
    subi r14, 8
    str r14, r0
    ret.l

; =====================================================================
;  HBW Memory & Core-Type Identification
; =====================================================================

; HBW-BASE ( -- addr )  read HBW math RAM base address from SysInfo
w_hbw_base:
    ldi64 r11, 0xFFFF_FF00_0000_0320    ; SysInfo + 0x20 = HBW_BASE
    ldn r0, r11
    subi r14, 8
    str r14, r0
    ret.l

; HBW-SIZE ( -- u )  read HBW math RAM size in bytes from SysInfo
w_hbw_size:
    ldi64 r11, 0xFFFF_FF00_0000_0328    ; SysInfo + 0x28 = HBW_SIZE
    ldn r0, r11
    subi r14, 8
    str r14, r0
    ret.l

; EXT-MEM-BASE ( -- addr )  read external memory base address from SysInfo
w_ext_mem_base:
    ldi64 r11, 0xFFFF_FF00_0000_0338    ; SysInfo + 0x38 = EXT_MEM_BASE
    ldn r0, r11
    subi r14, 8
    str r14, r0
    ret.l

; EXT-MEM-SIZE ( -- u )  read external memory size in bytes from SysInfo
w_ext_mem_size:
    ldi64 r11, 0xFFFF_FF00_0000_0340    ; SysInfo + 0x40 = EXT_MEM_SIZE
    ldn r0, r11
    subi r14, 8
    str r14, r0
    ret.l

; VRAM-BASE ( -- addr )  read dedicated VRAM base address from SysInfo
w_vram_base:
    ldi64 r11, 0xFFFF_FF00_0000_0350    ; SysInfo + 0x50 = VRAM_BASE
    ldn r0, r11
    subi r14, 8
    str r14, r0
    ret.l

; VRAM-SIZE ( -- u )  read dedicated VRAM size in bytes from SysInfo
w_vram_size:
    ldi64 r11, 0xFFFF_FF00_0000_0358    ; SysInfo + 0x58 = VRAM_SIZE
    ldn r0, r11
    subi r14, 8
    str r14, r0
    ret.l

; N-FULL ( -- n )  number of full (major) cores (from SysInfo)
w_n_full:
    ldi64 r11, 0xFFFF_FF00_0000_0348    ; SysInfo + 0x48 = NUM_FULL
    ldn r0, r11
    subi r14, 8
    str r14, r0
    ret.l

; MICRO? ( id -- flag )  true if core id is a micro-core (id >= N-FULL)
w_micro_q:
    ldn r0, r14                         ; R0 = core id
    ldi64 r11, 0xFFFF_FF00_0000_0348    ; SysInfo + 0x48 = NUM_FULL
    ldn r1, r11                         ; R1 = n_full_cores
    cmp r0, r1                          ; compare id with n_full
    ldi r1, 0
    lbrcc micro_q_no                    ; if id < n_full, not micro
    ldi64 r1, 0xFFFFFFFFFFFFFFFF        ; id >= n_full → true, every bit set
micro_q_no:
    str r14, r1                         ; replace TOS
    ret.l

; =====================================================================
;  Bounded output capture (OUT-CAPTURE-START / OUT-CAPTURE-END) and
;  on-machine token-stream event recorder (TOKEN-REC-START / END)
; =====================================================================

; OUT-CAPTURE-START ( buf cap -- )
w_out_capture_start:
    ldn r12, r14              ; cap
    addi r14, 8
    ldn r9, r14               ; buf
    addi r14, 8
    cmpi r9, 0
    lbreq .ocs_disable
    cmpi r12, 0
    lbrle .ocs_disable
    ldi64 r11, var_out_cap_buf
    str r11, r9
    ldi64 r11, var_out_cap_max
    str r11, r12
    ldi r0, 0
    ldi64 r11, var_out_cap_len
    str r11, r0
    ldi r0, 1
    ldi64 r11, var_out_cap_active
    str r11, r0
    ret.l
.ocs_disable:
    ldi r0, 0
    ldi64 r11, var_out_cap_active
    str r11, r0
    ret.l

; OUT-CAPTURE-END ( -- len )
w_out_capture_end:
    ldi r0, 0
    ldi64 r11, var_out_cap_active
    str r11, r0
    ldi64 r11, var_out_cap_len
    ldn r1, r11
    subi r14, 8
    str r14, r1
    ret.l

; TOKEN-REC-START ( buf cap -- )
w_token_rec_start:
    ldn r12, r14              ; cap
    addi r14, 8
    ldn r9, r14               ; buf
    addi r14, 8
    cmpi r9, 0
    lbreq .trs_disable
    cmpi r12, 0
    lbrle .trs_disable
    ldi64 r11, var_tokrec_buf
    str r11, r9
    ldi64 r11, var_tokrec_cap
    str r11, r12
    ldi r0, 0
    ldi64 r11, var_tokrec_pos
    str r11, r0
    ldi64 r11, var_tokrec_overflow
    str r11, r0
    ldi64 r11, var_tokrec_last_line
    str r11, r0
    ldi64 r11, var_tokrec_skip_flag
    str r11, r0
    ldi64 r11, var_eval_depth
    ldn r0, r11
    inc r0
    ldi64 r11, var_tokrec_depth
    str r11, r0
    ldi64 r11, var_dict_unlinks
    ldn r0, r11
    ldi64 r11, var_tokrec_unlinks
    str r11, r0
    ldi r0, 1
    ldi64 r11, var_tokrec_active
    str r11, r0
    ret.l
.trs_disable:
    ldi r0, 0
    ldi64 r11, var_tokrec_active
    str r11, r0
    ret.l

; TOKEN-REC-END ( -- log-len flags )
; flags bit 0 = overflow, bit 1 = dictionary unlinks changed during load.
w_token_rec_end:
    ldi r0, 0
    ldi64 r11, var_tokrec_active
    str r11, r0
    ldi64 r11, var_tokrec_pos
    ldn r9, r11
    ldi64 r11, var_tokrec_overflow
    ldn r0, r11
    cmpi r0, 0
    breq .tre_chk_unlinks
    ldi r0, 1
.tre_chk_unlinks:
    ldi64 r11, var_dict_unlinks
    ldn r1, r11
    ldi64 r11, var_tokrec_unlinks
    ldn r12, r11
    cmp r1, r12
    breq .tre_push
    ori r0, 2
.tre_push:
    subi r14, 8
    str r14, r9               ; log-len
    subi r14, 8
    str r14, r0               ; flags
    ret.l

; tokrec_note_skip: R1 = 1 (started) or 2 (ended inline). Preserves R0, R1.
tokrec_note_skip:
    ldi64 r11, var_tokrec_active
    ldn r11, r11
    cmpi r11, 0
    breq .tns_done
    subi r15, 8
    str r15, r0
    ldi64 r11, var_eval_depth
    ldn r0, r11
    ldi64 r11, var_tokrec_depth
    ldn r11, r11
    cmp r0, r11
    brne .tns_pop
    ldi64 r11, var_tokrec_skip_flag
    str r11, r1
.tns_pop:
    ldn r0, r15
    addi r15, 8
.tns_done:
    ret.l

; tokrec_at_depth: returns R0 = 1 if active & at depth & not overflowed, else 0.
tokrec_at_depth:
    ldi64 r11, var_tokrec_active
    ldn r0, r11
    cmpi r0, 0
    breq .tad_no
    ldi64 r11, var_eval_depth
    ldn r0, r11
    ldi64 r11, var_tokrec_depth
    ldn r1, r11
    cmp r0, r1
    brne .tad_no
    ldi64 r11, var_tokrec_overflow
    ldn r0, r11
    cmpi r0, 0
    brne .tad_no
    ldi r0, 1
    ret.l
.tad_no:
    ldi r0, 0
    ret.l

; tokrec_reserve: R12 = needed bytes. Returns R0=1 & R7=dest, or R0=0.
tokrec_reserve:
    ldi64 r11, tokrec_at_depth
    call.l r11
    cmpi r0, 0
    breq .tr_res_no
    ldi64 r11, var_tokrec_pos
    ldn r7, r11
    mov r0, r7
    add r0, r12
    cmp r0, r7
    brcc .tr_res_ovf
    ldi64 r11, var_tokrec_cap
    ldn r1, r11
    cmp r1, r0
    brcc .tr_res_ovf
    ldi64 r11, var_tokrec_pos
    str r11, r0
    ldi64 r11, var_tokrec_buf
    ldn r1, r11
    add r7, r1
    ldi r0, 1
    ret.l
.tr_res_ovf:
    ldi r0, 1
    ldi64 r11, var_tokrec_overflow
    str r11, r0
.tr_res_no:
    ldi r0, 0
    ret.l

; tokrec_write_le: write R12 bytes from R1 little-endian at R7, advancing R7.
tokrec_write_le:
    cmpi r12, 0
    breq .tr_wle_done
    st.b r7, r1
    inc r7
    lsri r1, 8
    dec r12
    br tokrec_write_le
.tr_wle_done:
    ret.l

; tokrec_copy_bytes: copy R12 bytes from R9 to R7, advancing R7 and R9.
tokrec_copy_bytes:
    cmpi r12, 0
    breq .tr_cb_done
    ld.b r0, r9
    st.b r7, r0
    inc r9
    inc r7
    dec r12
    br tokrec_copy_bytes
.tr_cb_done:
    ret.l

; tokrec_emit_line: emit EV_LINE [1:u8][line:u32_le] if EVAL-LINE changed.
tokrec_emit_line:
    ldi64 r11, var_eval_line
    ldn r0, r11
    ldi64 r11, var_tokrec_last_line
    ldn r1, r11
    cmp r0, r1
    breq .tr_el_done
    str r11, r0
    subi r15, 8
    str r15, r0
    ldi r12, 5
    ldi64 r11, tokrec_reserve
    call.l r11
    ldn r1, r15
    addi r15, 8
    cmpi r0, 0
    breq .tr_el_done
    ldi r0, 1
    st.b r7, r0
    inc r7
    ldi r12, 4
    ldi64 r11, tokrec_write_le
    call.l r11
.tr_el_done:
    ret.l

; tokrec_emit_skipped: emit EV_SKIPPED [4:u8] if active at depth.
tokrec_emit_skipped:
    ldi64 r11, tokrec_at_depth
    call.l r11
    cmpi r0, 0
    breq .tr_es_done
    ldi r12, 1
    ldi64 r11, tokrec_reserve
    call.l r11
    cmpi r0, 0
    breq .tr_es_done
    ldi r0, 4
    st.b r7, r0
.tr_es_done:
    ret.l

; tokrec_emit_number: emit EV_NUMBER [3:u8][val:u64_le].
tokrec_emit_number:
    ldi64 r11, tokrec_at_depth
    call.l r11
    cmpi r0, 0
    lbreq .tr_en_done
    ldi64 r11, tokrec_emit_line
    call.l r11
    ldi r12, 9
    ldi64 r11, tokrec_reserve
    call.l r11
    cmpi r0, 0
    lbreq .tr_en_done
    ldi r0, 3
    st.b r7, r0
    inc r7
    ldi64 r11, var_tokrec_num
    ldn r1, r11
    ldi r12, 8
    ldi64 r11, tokrec_write_le
    call.l r11
.tr_en_done:
    ret.l

; tokrec_emit_word_compiled: emit EV_WORD with text_len=0 for compiled word.
tokrec_emit_word_compiled:
    ldi64 r11, tokrec_at_depth
    call.l r11
    cmpi r0, 0
    lbreq .tr_wc_done
    ldi64 r11, var_word_len
    ldn r12, r11
    ldi r1, 255
    cmp r1, r12
    lbrcc .tr_wc_ovf
    ldi64 r11, tokrec_emit_line
    call.l r11
    ldi64 r11, var_word_len
    ldn r12, r11
    addi r12, 11
    ldi64 r11, tokrec_reserve
    call.l r11
    cmpi r0, 0
    lbreq .tr_wc_done
    ldi r0, 2
    st.b r7, r0
    inc r7
    ldi64 r11, var_tokrec_cand
    ldn r1, r11
    ldi r12, 8
    ldi64 r11, tokrec_write_le
    call.l r11
    ldi64 r11, var_word_len
    ldn r12, r11
    st.b r7, r12
    inc r7
    ldi r0, 0
    st.b r7, r0
    inc r7
    ldi64 r11, var_word_addr
    ldn r9, r11
    ldi64 r11, tokrec_copy_bytes
    call.l r11
    ret.l
.tr_wc_ovf:
    ldi r0, 1
    ldi64 r11, var_tokrec_overflow
    str r11, r0
.tr_wc_done:
    ret.l

; tokrec_before_run: snapshot entry, >IN, LATEST, and word name before call.l r9.
; Preserves R9 (code pointer).
tokrec_before_run:
    subi r15, 8
    str r15, r9               ; preserve code pointer
    ldi64 r11, tokrec_at_depth
    call.l r11
    cmpi r0, 0
    lbreq .tr_br_done
    ldi64 r11, var_tokrec_cand
    ldn r0, r11
    ldi64 r11, var_tokrec_entry
    str r11, r0
    ldi64 r11, var_to_in
    ldn r0, r11
    ldi64 r11, var_tokrec_to_in
    str r11, r0
    ldi64 r11, var_latest
    ldn r0, r11
    ldi64 r11, var_tokrec_latest
    str r11, r0
    ldi r0, 0
    ldi64 r11, var_tokrec_skip_flag
    str r11, r0
    ldi64 r11, var_word_len
    ldn r12, r11
    ldi r1, 255
    cmp r1, r12
    lbrcc .tr_br_ovf
    ldi64 r11, var_tokrec_wlen
    str r11, r12
    ldi64 r11, var_word_addr
    ldn r9, r11
    ldi64 r7, tokrec_name_buf
    ldi64 r11, tokrec_copy_bytes
    call.l r11
    br .tr_br_done
.tr_br_ovf:
    ldi r0, 1
    ldi64 r11, var_tokrec_overflow
    str r11, r0
.tr_br_done:
    ldn r9, r15
    addi r15, 8
    ret.l

; tokrec_after_run: emit EV_WORD (with taken text), optional inline EV_SKIPPED,
; and optional EV_DEFINED if LATEST changed.
tokrec_after_run:
    ldi64 r11, tokrec_at_depth
    call.l r11
    cmpi r0, 0
    lbreq .tr_ar_done
    ; Determine taken text length
    ldi r12, 0                ; default text_len = 0
    ldi64 r11, var_tokrec_skip_flag
    ldn r0, r11
    cmpi r0, 0
    brne .tr_ar_tlen_ready    ; [IF]/[ELSE] skip takes no TEXT
    ; Check '(' paren comment (len 1, byte 0x28)
    ldi64 r11, var_tokrec_wlen
    ldn r0, r11
    cmpi r0, 1
    brne .tr_ar_calc_text
    ldi64 r11, tokrec_name_buf
    ld.b r0, r11
    cmpi r0, 0x28
    breq .tr_ar_tlen_ready
.tr_ar_calc_text:
    ldi64 r11, var_to_in
    ldn r0, r11
    ldi64 r11, var_tokrec_to_in
    ldn r1, r11
    cmp r1, r0
    brcs .tr_ar_tlen_ready    ; to_in_before >= to_in_after -> 0
    mov r12, r0
    sub r12, r1               ; text_len = end - start
    ldi r1, 255
    cmp r1, r12
    lbrcc .tr_ar_ovf
.tr_ar_tlen_ready:
    ldi64 r11, var_tokrec_tlen
    str r11, r12
    ldi64 r11, tokrec_emit_line
    call.l r11
    ldi64 r11, var_tokrec_wlen
    ldn r0, r11
    ldi64 r11, var_tokrec_tlen
    ldn r12, r11
    add r12, r0
    addi r12, 11
    ldi64 r11, tokrec_reserve
    call.l r11
    cmpi r0, 0
    lbreq .tr_ar_done
    ldi r0, 2
    st.b r7, r0
    inc r7
    ldi64 r11, var_tokrec_entry
    ldn r1, r11
    ldi r12, 8
    ldi64 r11, tokrec_write_le
    call.l r11
    ldi64 r11, var_tokrec_wlen
    ldn r0, r11
    st.b r7, r0
    inc r7
    ldi64 r11, var_tokrec_tlen
    ldn r1, r11
    st.b r7, r1
    inc r7
    mov r12, r0
    ldi64 r9, tokrec_name_buf
    ldi64 r11, tokrec_copy_bytes
    call.l r11
    ldi64 r11, var_tokrec_tlen
    ldn r12, r11
    cmpi r12, 0
    breq .tr_ar_chk_skip
    ldi64 r9, tib_buffer
    ldi64 r11, var_tokrec_to_in
    ldn r0, r11
    add r9, r0
    ldi64 r11, tokrec_copy_bytes
    call.l r11
.tr_ar_chk_skip:
    ldi64 r11, var_tokrec_skip_flag
    ldn r0, r11
    ldi r1, 0
    str r11, r1
    cmpi r0, 2
    brne .tr_ar_chk_def
    ldi64 r11, tokrec_emit_skipped
    call.l r11
.tr_ar_chk_def:
    ldi64 r11, var_latest
    ldn r0, r11
    cmpi r0, 0
    lbreq .tr_ar_done
    ldi64 r11, var_tokrec_latest
    ldn r1, r11
    cmp r0, r1
    lbreq .tr_ar_done
    subi r15, 8
    str r15, r0
    ldi r12, 9
    ldi64 r11, tokrec_reserve
    call.l r11
    ldn r1, r15
    addi r15, 8
    cmpi r0, 0
    lbreq .tr_ar_done
    ldi r0, 5
    st.b r7, r0
    inc r7
    ldi r12, 8
    ldi64 r11, tokrec_write_le
    call.l r11
    ret.l
.tr_ar_ovf:
    ldi r0, 1
    ldi64 r11, var_tokrec_overflow
    str r11, r0
.tr_ar_done:
    ret.l

; =====================================================================
;  Dictionary
; =====================================================================
;  Each entry:
;    [link : 8 bytes]  pointer to previous entry (0 = end)
;    [flags+len : 1]   bit7=IMMEDIATE, bits 6:0 = name length
;    [name : N bytes]
;    [pad : 0-1 bytes] to 2-byte align
;    [trampoline code]  ldi64 r11,<impl>; call.l r11; ret.l  (13 bytes)
;
;  Built from first (link=0) to last.  "latest_entry" labels the final one.

; === DUP ===
d_dup:
    .dq 0
    .db 3
    .ascii "DUP"
    ldi64 r11, w_dup
    call.l r11
    ret.l

; === DROP ===
d_drop:
    .dq d_dup
    .db 4
    .ascii "DROP"
    ldi64 r11, w_drop
    call.l r11
    ret.l

; === SWAP ===
d_swap:
    .dq d_drop
    .db 4
    .ascii "SWAP"
    ldi64 r11, w_swap
    call.l r11
    ret.l

; === OVER ===
d_over:
    .dq d_swap
    .db 4
    .ascii "OVER"
    ldi64 r11, w_over
    call.l r11
    ret.l

; === ROT ===
d_rot:
    .dq d_over
    .db 3
    .ascii "ROT"
    ldi64 r11, w_rot
    call.l r11
    ret.l

; === NIP ===
d_nip:
    .dq d_rot
    .db 3
    .ascii "NIP"
    ldi64 r11, w_nip
    call.l r11
    ret.l

; === TUCK ===
d_tuck:
    .dq d_nip
    .db 4
    .ascii "TUCK"
    ldi64 r11, w_tuck
    call.l r11
    ret.l

; === 2DUP ===
d_2dup:
    .dq d_tuck
    .db 4
    .ascii "2DUP"
    ldi64 r11, w_2dup
    call.l r11
    ret.l

; === 2DROP ===
d_2drop:
    .dq d_2dup
    .db 5
    .ascii "2DROP"
    ldi64 r11, w_2drop
    call.l r11
    ret.l

; === DEPTH ===
d_depth:
    .dq d_2drop
    .db 5
    .ascii "DEPTH"
    ldi64 r11, w_depth
    call.l r11
    ret.l

; === PICK ===
d_pick:
    .dq d_depth
    .db 4
    .ascii "PICK"
    ldi64 r11, w_pick
    call.l r11
    ret.l

; === ROLL ===
d_roll:
    .dq d_pick
    .db 4
    .ascii "ROLL"
    ldi64 r11, w_roll
    call.l r11
    ret.l

; === + ===
d_plus:
    .dq d_roll
    .db 1
    .ascii "+"
    ldi64 r11, w_plus
    call.l r11
    ret.l

; === - ===
d_minus:
    .dq d_plus
    .db 1
    .ascii "-"
    ldi64 r11, w_minus
    call.l r11
    ret.l

; === * ===
d_star:
    .dq d_minus
    .db 1
    .ascii "*"
    ldi64 r11, w_star
    call.l r11
    ret.l

; === UM* ===
d_um_star:
    .dq d_star
    .db 3
    .ascii "UM*"
    ldi64 r11, w_um_star
    call.l r11
    ret.l

; === / ===
d_slash:
    .dq d_um_star
    .db 1
    .ascii "/"
    ldi64 r11, w_slash
    call.l r11
    ret.l

; === MOD ===
d_mod:
    .dq d_slash
    .db 3
    .ascii "MOD"
    ldi64 r11, w_mod
    call.l r11
    ret.l

; === /MOD ===
d_slashmod:
    .dq d_mod
    .db 4
    .ascii "/MOD"
    ldi64 r11, w_slashmod
    call.l r11
    ret.l

; === NEGATE ===
d_negate:
    .dq d_slashmod
    .db 6
    .ascii "NEGATE"
    ldi64 r11, w_negate
    call.l r11
    ret.l

; === ABS ===
d_abs:
    .dq d_negate
    .db 3
    .ascii "ABS"
    ldi64 r11, w_abs
    call.l r11
    ret.l

; === 1+ ===
d_1plus:
    .dq d_abs
    .db 2
    .ascii "1+"
    ldi64 r11, w_1plus
    call.l r11
    ret.l

; === 1- ===
d_1minus:
    .dq d_1plus
    .db 2
    .ascii "1-"
    ldi64 r11, w_1minus
    call.l r11
    ret.l

; === AND ===
d_and:
    .dq d_1minus
    .db 3
    .ascii "AND"
    ldi64 r11, w_and
    call.l r11
    ret.l

; === OR ===
d_or:
    .dq d_and
    .db 2
    .ascii "OR"
    ldi64 r11, w_or
    call.l r11
    ret.l

; === XOR ===
d_xor:
    .dq d_or
    .db 3
    .ascii "XOR"
    ldi64 r11, w_xor
    call.l r11
    ret.l

; === INVERT ===
d_invert:
    .dq d_xor
    .db 6
    .ascii "INVERT"
    ldi64 r11, w_invert
    call.l r11
    ret.l

; === LSHIFT ===
d_lshift:
    .dq d_invert
    .db 6
    .ascii "LSHIFT"
    ldi64 r11, w_lshift
    call.l r11
    ret.l

; === RSHIFT ===
d_rshift:
    .dq d_lshift
    .db 6
    .ascii "RSHIFT"
    ldi64 r11, w_rshift
    call.l r11
    ret.l

; === POPCNT ===
d_popcnt:
    .dq d_rshift
    .db 6
    .ascii "POPCNT"
    ldi64 r11, w_popcnt
    call.l r11
    ret.l

; === CLZ ===
d_clz:
    .dq d_popcnt
    .db 3
    .ascii "CLZ"
    ldi64 r11, w_clz
    call.l r11
    ret.l

; === CTZ ===
d_ctz:
    .dq d_clz
    .db 3
    .ascii "CTZ"
    ldi64 r11, w_ctz
    call.l r11
    ret.l

; === BITREV ===
d_bitrev:
    .dq d_ctz
    .db 6
    .ascii "BITREV"
    ldi64 r11, w_bitrev
    call.l r11
    ret.l

; === BSWAP ===
d_bswap:
    .dq d_bitrev
    .db 5
    .ascii "BSWAP"
    ldi64 r11, w_bswap
    call.l r11
    ret.l

; === NTOH ===
d_ntoh:
    .dq d_bswap
    .db 4
    .ascii "NTOH"
    ldi64 r11, w_ntoh
    call.l r11
    ret.l

; === HTON ===
d_hton:
    .dq d_ntoh
    .db 4
    .ascii "HTON"
    ldi64 r11, w_ntoh
    call.l r11
    ret.l

; === NTOH32 ===
d_ntoh32:
    .dq d_hton
    .db 6
    .ascii "NTOH32"
    ldi64 r11, w_ntoh32
    call.l r11
    ret.l

; === HTON32 ===
d_hton32:
    .dq d_ntoh32
    .db 6
    .ascii "HTON32"
    ldi64 r11, w_ntoh32
    call.l r11
    ret.l

; === NTOH16 ===
d_ntoh16:
    .dq d_hton32
    .db 6
    .ascii "NTOH16"
    ldi64 r11, w_ntoh16
    call.l r11
    ret.l

; === HTON16 ===
d_hton16:
    .dq d_ntoh16
    .db 6
    .ascii "HTON16"
    ldi64 r11, w_ntoh16
    call.l r11
    ret.l

; === POOL-ALLOC ===
d_pool_alloc:
    .dq d_hton16
    .db 10
    .ascii "POOL-ALLOC"
    ldi64 r11, w_pool_alloc
    call.l r11
    ret.l

; === POOL-FREE ===
d_pool_free:
    .dq d_pool_alloc
    .db 9
    .ascii "POOL-FREE"
    ldi64 r11, w_pool_free
    call.l r11
    ret.l

; === POOL-COUNT ===
d_pool_count:
    .dq d_pool_free
    .db 10
    .ascii "POOL-COUNT"
    ldi64 r11, w_pool_count
    call.l r11
    ret.l

; === = ===
d_equal:
    .dq d_pool_count
    .db 1
    .ascii "="
    ldi64 r11, w_equal
    call.l r11
    ret.l

; === < ===
d_less:
    .dq d_equal
    .db 1
    .ascii "<"
    ldi64 r11, w_less
    call.l r11
    ret.l

; === > ===
d_greater:
    .dq d_less
    .db 1
    .ascii ">"
    ldi64 r11, w_greater
    call.l r11
    ret.l

; === 0= ===
d_0eq:
    .dq d_greater
    .db 2
    .ascii "0="
    ldi64 r11, w_0eq
    call.l r11
    ret.l

; === 0< ===
d_0lt:
    .dq d_0eq
    .db 2
    .ascii "0<"
    ldi64 r11, w_0lt
    call.l r11
    ret.l

; === @ ===
d_fetch:
    .dq d_0lt
    .db 1
    .ascii "@"
    ldi64 r11, w_fetch
    call.l r11
    ret.l

; === ! ===
d_store:
    .dq d_fetch
    .db 1
    .ascii "!"
    ldi64 r11, w_store
    call.l r11
    ret.l

; === C@ ===
d_cfetch:
    .dq d_store
    .db 2
    .ascii "C@"
    ldi64 r11, w_cfetch
    call.l r11
    ret.l

; === C! ===
d_cstore:
    .dq d_cfetch
    .db 2
    .ascii "C!"
    ldi64 r11, w_cstore
    call.l r11
    ret.l

; === ON ===
d_on:
    .dq d_cstore
    .db 2
    .ascii "ON"
    ldi64 r11, w_on
    call.l r11
    ret.l

; === 2! ===
d_2store:
    .dq d_on
    .db 2
    .ascii "2!"
    ldi64 r11, w_2store
    call.l r11
    ret.l

; === 2@ ===
d_2fetch:
    .dq d_2store
    .db 2
    .ascii "2@"
    ldi64 r11, w_2fetch
    call.l r11
    ret.l

; === HERE ===
d_here:
    .dq d_2fetch
    .db 4
    .ascii "HERE"
    ldi64 r11, w_here
    call.l r11
    ret.l

; === ALLOT ===
d_allot:
    .dq d_here
    .db 5
    .ascii "ALLOT"
    ldi64 r11, w_allot
    call.l r11
    ret.l

; === , ===
d_comma:
    .dq d_allot
    .db 1
    .ascii ","
    ldi64 r11, w_comma
    call.l r11
    ret.l

; === C, ===
d_ccomma:
    .dq d_comma
    .db 2
    .ascii "C,"
    ldi64 r11, w_ccomma
    call.l r11
    ret.l

; === EMIT ===
d_emit:
    .dq d_ccomma
    .db 4
    .ascii "EMIT"
    ldi64 r11, w_emit
    call.l r11
    ret.l

; === KEY ===
d_key:
    .dq d_emit
    .db 3
    .ascii "KEY"
    ldi64 r11, w_key
    call.l r11
    ret.l

; === KEY? ===
d_key_query:
    .dq d_key
    .db 4
    .ascii "KEY?"
    ldi64 r11, w_key_query
    call.l r11
    ret.l

; === CR ===
d_cr:
    .dq d_key_query
    .db 2
    .ascii "CR"
    ldi64 r11, w_cr
    call.l r11
    ret.l

; === . ===
d_dot:
    .dq d_cr
    .db 1
    .ascii "."
    ldi64 r11, w_dot
    call.l r11
    ret.l

; === U. ===
d_udot:
    .dq d_dot
    .db 2
    .ascii "U."
    ldi64 r11, w_udot
    call.l r11
    ret.l

; === .S ===
d_dotS:
    .dq d_udot
    .db 2
    .ascii ".S"
    ldi64 r11, w_dotS
    call.l r11
    ret.l

; === HEX ===
d_hex:
    .dq d_dotS
    .db 3
    .ascii "HEX"
    ldi64 r11, w_hex
    call.l r11
    ret.l

; === DECIMAL ===
d_decimal:
    .dq d_hex
    .db 7
    .ascii "DECIMAL"
    ldi64 r11, w_decimal
    call.l r11
    ret.l

; === BASE ===
d_base:
    .dq d_decimal
    .db 4
    .ascii "BASE"
    ldi64 r11, w_base_addr
    call.l r11
    ret.l

; === WORDS ===
d_words:
    .dq d_base
    .db 5
    .ascii "WORDS"
    ldi64 r11, w_words
    call.l r11
    ret.l

; === BYE ===
d_bye:
    .dq d_words
    .db 3
    .ascii "BYE"
    ldi64 r11, w_bye
    call.l r11
    ret.l

; === DUMP ===
d_dump:
    .dq d_bye
    .db 4
    .ascii "DUMP"
    ldi64 r11, w_dump
    call.l r11
    ret.l

; === FILL ===
d_fill:
    .dq d_dump
    .db 4
    .ascii "FILL"
    ldi64 r11, w_fill
    call.l r11
    ret.l

; === WFILL ===
d_wfill:
    .dq d_fill
    .db 5
    .ascii "WFILL"
    ldi64 r11, w_wfill
    call.l r11
    ret.l

; === RECT-FILL ===
d_rect_fill:
    .dq d_wfill
    .db 9
    .ascii "RECT-FILL"
    ldi64 r11, w_rect_fill
    call.l r11
    ret.l

; === BLIT-GLYPH ===
d_blit_glyph:
    .dq d_rect_fill
    .db 10
    .ascii "BLIT-GLYPH"
    ldi64 r11, w_blit_glyph
    call.l r11
    ret.l

; === BLIT-STRING ===
d_blit_string:
    .dq d_blit_glyph
    .db 11
    .ascii "BLIT-STRING"
    ldi64 r11, w_blit_string
    call.l r11
    ret.l

; === VRAM-COPY ===
d_vram_copy:
    .dq d_blit_string
    .db 9
    .ascii "VRAM-COPY"
    ldi64 r11, w_vram_copy
    call.l r11
    ret.l

; === TI ===
d_ti:
    .dq d_vram_copy
    .db 2
    .ascii "TI"
    ldi64 r11, w_ti
    call.l r11
    ret.l

; === TVIEW ===
d_tview:
    .dq d_ti
    .db 5
    .ascii "TVIEW"
    ldi64 r11, w_tview
    call.l r11
    ret.l

; === TFILL ===
d_tfill:
    .dq d_tview
    .db 5
    .ascii "TFILL"
    ldi64 r11, w_tfill
    call.l r11
    ret.l

; === TSRC0! ===
d_tsrc0:
    .dq d_tfill
    .db 6
    .ascii "TSRC0!"
    ldi64 r11, w_tsrc0
    call.l r11
    ret.l

; === TSRC1! ===
d_tsrc1:
    .dq d_tsrc0
    .db 6
    .ascii "TSRC1!"
    ldi64 r11, w_tsrc1
    call.l r11
    ret.l

; === TDST! ===
d_tdst:
    .dq d_tsrc1
    .db 5
    .ascii "TDST!"
    ldi64 r11, w_tdst
    call.l r11
    ret.l

; === TMODE! ===
d_tmode:
    .dq d_tdst
    .db 6
    .ascii "TMODE!"
    ldi64 r11, w_tmode
    call.l r11
    ret.l

; === TCTRL! ===
d_tctrl:
    .dq d_tmode
    .db 6
    .ascii "TCTRL!"
    ldi64 r11, w_tctrl
    call.l r11
    ret.l

; === TADD ===
d_tadd:
    .dq d_tctrl
    .db 4
    .ascii "TADD"
    ldi64 r11, w_tadd
    call.l r11
    ret.l

; === TSUB ===
d_tsub:
    .dq d_tadd
    .db 4
    .ascii "TSUB"
    ldi64 r11, w_tsub
    call.l r11
    ret.l

; === TAND ===
d_tand:
    .dq d_tsub
    .db 4
    .ascii "TAND"
    ldi64 r11, w_tand
    call.l r11
    ret.l

; === TOR ===
d_tor:
    .dq d_tand
    .db 3
    .ascii "TOR"
    ldi64 r11, w_tor
    call.l r11
    ret.l

; === TXOR ===
d_txor:
    .dq d_tor
    .db 4
    .ascii "TXOR"
    ldi64 r11, w_txor
    call.l r11
    ret.l

; === TMUL ===
d_tmul:
    .dq d_txor
    .db 4
    .ascii "TMUL"
    ldi64 r11, w_tmul
    call.l r11
    ret.l

; === TDOT ===
d_tdot:
    .dq d_tmul
    .db 4
    .ascii "TDOT"
    ldi64 r11, w_tdot
    call.l r11
    ret.l

; === TSUM ===
d_tsum:
    .dq d_tdot
    .db 4
    .ascii "TSUM"
    ldi64 r11, w_tsum
    call.l r11
    ret.l

; === TMIN ===
d_tmin:
    .dq d_tsum
    .db 4
    .ascii "TMIN"
    ldi64 r11, w_tmin
    call.l r11
    ret.l

; === TMAX ===
d_tmax:
    .dq d_tmin
    .db 4
    .ascii "TMAX"
    ldi64 r11, w_tmax
    call.l r11
    ret.l

; === TTRANS ===
d_ttrans:
    .dq d_tmax
    .db 6
    .ascii "TTRANS"
    ldi64 r11, w_ttrans
    call.l r11
    ret.l

; === TZERO ===
d_tzero:
    .dq d_ttrans
    .db 5
    .ascii "TZERO"
    ldi64 r11, w_tzero
    call.l r11
    ret.l

; === CYCLES ===
d_cycles:
    .dq d_tzero
    .db 6
    .ascii "CYCLES"
    ldi64 r11, w_cycles
    call.l r11
    ret.l

; === ACC@ ===
d_acc_fetch:
    .dq d_cycles
    .db 4
    .ascii "ACC@"
    ldi64 r11, w_acc_fetch
    call.l r11
    ret.l

; === ACC1@ ===
d_acc1_fetch:
    .dq d_acc_fetch
    .db 5
    .ascii "ACC1@"
    ldi64 r11, w_acc1_fetch
    call.l r11
    ret.l

; === ACC2@ ===
d_acc2_fetch:
    .dq d_acc1_fetch
    .db 5
    .ascii "ACC2@"
    ldi64 r11, w_acc2_fetch
    call.l r11
    ret.l

; === ACC3@ ===
d_acc3_fetch:
    .dq d_acc2_fetch
    .db 5
    .ascii "ACC3@"
    ldi64 r11, w_acc3_fetch
    call.l r11
    ret.l

; === TPOPCNT ===
d_tpopcnt:
    .dq d_acc3_fetch
    .db 7
    .ascii "TPOPCNT"
    ldi64 r11, w_tpopcnt
    call.l r11
    ret.l

; === TL1 ===
d_tl1:
    .dq d_tpopcnt
    .db 3
    .ascii "TL1"
    ldi64 r11, w_tl1
    call.l r11
    ret.l

; === TEMIN ===
d_temin:
    .dq d_tl1
    .db 5
    .ascii "TEMIN"
    ldi64 r11, w_temin
    call.l r11
    ret.l

; === TEMAX ===
d_temax:
    .dq d_temin
    .db 5
    .ascii "TEMAX"
    ldi64 r11, w_temax
    call.l r11
    ret.l

; === TSUMSQ ===
d_tsumsq:
    .dq d_temax
    .db 6
    .ascii "TSUMSQ"
    ldi64 r11, w_tsumsq
    call.l r11
    ret.l

; === TMINIDX ===
d_tminidx:
    .dq d_tsumsq
    .db 7
    .ascii "TMINIDX"
    ldi64 r11, w_tminidx
    call.l r11
    ret.l

; === TMAXIDX ===
d_tmaxidx:
    .dq d_tminidx
    .db 7
    .ascii "TMAXIDX"
    ldi64 r11, w_tmaxidx
    call.l r11
    ret.l

; === TWMUL ===
d_twmul:
    .dq d_tmaxidx
    .db 5
    .ascii "TWMUL"
    ldi64 r11, w_twmul
    call.l r11
    ret.l

; === TMAC ===
d_tmac:
    .dq d_twmul
    .db 4
    .ascii "TMAC"
    ldi64 r11, w_tmac
    call.l r11
    ret.l

; === TFMA ===
d_tfma:
    .dq d_tmac
    .db 4
    .ascii "TFMA"
    ldi64 r11, w_tfma
    call.l r11
    ret.l

; === TDOTACC ===
d_tdotacc:
    .dq d_tfma
    .db 7
    .ascii "TDOTACC"
    ldi64 r11, w_tdotacc
    call.l r11
    ret.l

; === TABS ===
d_tabs:
    .dq d_tdotacc
    .db 4
    .ascii "TABS"
    ldi64 r11, w_tabs
    call.l r11
    ret.l

; === TMODE@ ===
d_tmode_fetch:
    .dq d_tabs
    .db 6
    .ascii "TMODE@"
    ldi64 r11, w_tmode_fetch
    call.l r11
    ret.l

; === TCTRL@ ===
d_tctrl_fetch:
    .dq d_tmode_fetch
    .db 6
    .ascii "TCTRL@"
    ldi64 r11, w_tctrl_fetch
    call.l r11
    ret.l

; === EXECUTE ===
d_execute:
    .dq d_tctrl_fetch
    .db 7
    .ascii "EXECUTE"
    ldi64 r11, w_execute
    call.l r11
    ret.l

; === ' (tick) ===
d_tick:
    .dq d_execute
    .db 1
    .ascii "'"
    ldi64 r11, w_tick
    call.l r11
    ret.l

; === ['] (bracket-tick, IMMEDIATE) ===
d_bracket_tick:
    .dq d_tick
    .db 0x83
    .ascii "[']"
    ldi64 r11, w_bracket_tick
    call.l r11
    ret.l

; === >BODY ===
d_to_body:
    .dq d_bracket_tick
    .db 5
    .ascii ">BODY"
    ldi64 r11, w_to_body
    call.l r11
    ret.l

; === : (colon) ===
d_colon:
    .dq d_to_body
    .db 1
    .ascii ":"
    ldi64 r11, w_colon
    call.l r11
    ret.l

; === ; (semicolon, IMMEDIATE) ===
d_semicolon:
    .dq d_colon
    .db 0x81
    .ascii ";"
    ldi64 r11, w_semicolon
    call.l r11
    ret.l

; === IF (IMMEDIATE) ===
d_if:
    .dq d_semicolon
    .db 0x82                  ; IMMEDIATE | len 2
    .ascii "IF"
    ldi64 r11, w_if
    call.l r11
    ret.l

; === ELSE (IMMEDIATE) ===
d_else:
    .dq d_if
    .db 0x84                  ; IMMEDIATE | len 4
    .ascii "ELSE"
    ldi64 r11, w_else
    call.l r11
    ret.l

; === THEN (IMMEDIATE) ===
d_then:
    .dq d_else
    .db 0x84                  ; IMMEDIATE | len 4
    .ascii "THEN"
    ldi64 r11, w_then
    call.l r11
    ret.l

; === BEGIN (IMMEDIATE) ===
d_begin:
    .dq d_then
    .db 0x85                  ; IMMEDIATE | len 5
    .ascii "BEGIN"
    ldi64 r11, w_begin
    call.l r11
    ret.l

; === UNTIL (IMMEDIATE) ===
d_until:
    .dq d_begin
    .db 0x85                  ; IMMEDIATE | len 5
    .ascii "UNTIL"
    ldi64 r11, w_until
    call.l r11
    ret.l

; === WHILE (IMMEDIATE) ===
d_while:
    .dq d_until
    .db 0x85                  ; IMMEDIATE | len 5
    .ascii "WHILE"
    ldi64 r11, w_while
    call.l r11
    ret.l

; === REPEAT (IMMEDIATE) ===
d_repeat:
    .dq d_while
    .db 0x86                  ; IMMEDIATE | len 6
    .ascii "REPEAT"
    ldi64 r11, w_repeat
    call.l r11
    ret.l

; === CASE (IMMEDIATE) ===
d_case:
    .dq d_repeat
    .db 0x84                  ; IMMEDIATE | len 4
    .ascii "CASE"
    ldi64 r11, w_case
    call.l r11
    ret.l

; === OF (IMMEDIATE) ===
d_of:
    .dq d_case
    .db 0x82                  ; IMMEDIATE | len 2
    .ascii "OF"
    ldi64 r11, w_of
    call.l r11
    ret.l

; === ENDOF (IMMEDIATE) ===
d_endof:
    .dq d_of
    .db 0x85                  ; IMMEDIATE | len 5
    .ascii "ENDOF"
    ldi64 r11, w_endof
    call.l r11
    ret.l

; === ENDCASE (IMMEDIATE) ===
d_endcase:
    .dq d_endof
    .db 0x87                  ; IMMEDIATE | len 7
    .ascii "ENDCASE"
    ldi64 r11, w_endcase
    call.l r11
    ret.l

; === DO (IMMEDIATE) ===
d_do:
    .dq d_endcase
    .db 0x82                  ; IMMEDIATE | len 2
    .ascii "DO"
    ldi64 r11, w_do
    call.l r11
    ret.l

; === ?DO (IMMEDIATE) ===
d_qdo:
    .dq d_do
    .db 0x83                  ; IMMEDIATE | len 3
    .ascii "?DO"
    ldi64 r11, w_qdo
    call.l r11
    ret.l

; === LOOP (IMMEDIATE) ===
d_loop:
    .dq d_qdo
    .db 0x84                  ; IMMEDIATE | len 4
    .ascii "LOOP"
    ldi64 r11, w_loop
    call.l r11
    ret.l

; === I ===
d_i:
    .dq d_loop
    .db 1
    .ascii "I"
    ldi64 r11, w_i
    call.l r11
    ret.l

; === VARIABLE ===
d_variable:
    .dq d_i
    .db 8
    .ascii "VARIABLE"
    ldi64 r11, w_variable
    call.l r11
    ret.l

; === CONSTANT ===
d_constant:
    .dq d_variable
    .db 8
    .ascii "CONSTANT"
    ldi64 r11, w_constant
    call.l r11
    ret.l

; === TYPE ===
d_type:
    .dq d_constant
    .db 4
    .ascii "TYPE"
    ldi64 r11, w_type
    call.l r11
    ret.l

; === SPACE ===
d_space:
    .dq d_type
    .db 5
    .ascii "SPACE"
    ldi64 r11, w_space
    call.l r11
    ret.l

; === SPACES ===
d_spaces:
    .dq d_space
    .db 6
    .ascii "SPACES"
    ldi64 r11, w_spaces
    call.l r11
    ret.l

; === ." (IMMEDIATE) ===
d_dotquote:
    .dq d_spaces
    .db 0x82                  ; IMMEDIATE | len 2
    .ascii ".\""
    ldi64 r11, w_dotquote
    call.l r11
    ret.l

; === ACCEPT ===
d_accept:
    .dq d_dotquote
    .db 6
    .ascii "ACCEPT"
    ldi64 r11, w_accept
    call.l r11
    ret.l

; === NET-STATUS ===
d_net_status:
    .dq d_accept
    .db 10
    .ascii "NET-STATUS"
    ldi64 r11, w_net_status
    call.l r11
    ret.l

; === NET-SEND ===
d_net_send:
    .dq d_net_status
    .db 8
    .ascii "NET-SEND"
    ldi64 r11, w_net_send
    call.l r11
    ret.l

; === NET-RECV ===
d_net_recv:
    .dq d_net_send
    .db 8
    .ascii "NET-RECV"
    ldi64 r11, w_net_recv
    call.l r11
    ret.l

; === NET-MAC@ ===
d_net_mac:
    .dq d_net_recv
    .db 8
    .ascii "NET-MAC@"
    ldi64 r11, w_net_mac
    call.l r11
    ret.l

; === DISK@ ===
d_disk_status:
    .dq d_net_mac
    .db 5
    .ascii "DISK@"
    ldi64 r11, w_disk_status
    call.l r11
    ret.l

; === DISK-SEC! ===
d_disk_sec_store:
    .dq d_disk_status
    .db 9
    .ascii "DISK-SEC!"
    ldi64 r11, w_disk_sec_store
    call.l r11
    ret.l

; === DISK-DMA! ===
d_disk_dma_store:
    .dq d_disk_sec_store
    .db 9
    .ascii "DISK-DMA!"
    ldi64 r11, w_disk_dma_store
    call.l r11
    ret.l

; === DISK-N! ===
d_disk_n_store:
    .dq d_disk_dma_store
    .db 7
    .ascii "DISK-N!"
    ldi64 r11, w_disk_n_store
    call.l r11
    ret.l

; === DISK-READ ===
d_disk_read:
    .dq d_disk_n_store
    .db 9
    .ascii "DISK-READ"
    ldi64 r11, w_disk_read
    call.l r11
    ret.l

; === DISK-WRITE ===
d_disk_write:
    .dq d_disk_read
    .db 10
    .ascii "DISK-WRITE"
    ldi64 r11, w_disk_write
    call.l r11
    ret.l

; === DISK-FLUSH ===
d_disk_flush:
    .dq d_disk_write
    .db 10
    .ascii "DISK-FLUSH"
    ldi64 r11, w_disk_flush
    call.l r11
    ret.l

; === DISK-SECTORS ===
d_disk_sectors:
    .dq d_disk_flush
    .db 12
    .ascii "DISK-SECTORS"
    ldi64 r11, w_disk_sectors
    call.l r11
    ret.l

; === DISK-MEDIA-GEN ===
d_disk_media_gen:
    .dq d_disk_sectors
    .db 14
    .ascii "DISK-MEDIA-GEN"
    ldi64 r11, w_disk_media_gen
    call.l r11
    ret.l

; === DISK-CAPS ===
d_disk_caps:
    .dq d_disk_media_gen
    .db 9
    .ascii "DISK-CAPS"
    ldi64 r11, w_disk_caps
    call.l r11
    ret.l

; === DISK-READ-CHECKED ===
d_disk_read_checked:
    .dq d_disk_caps
    .db 17
    .ascii "DISK-READ-CHECKED"
    ldi64 r11, w_disk_read_checked
    call.l r11
    ret.l

; === DISK-WRITE-CHECKED ===
d_disk_write_checked:
    .dq d_disk_read_checked
    .db 18
    .ascii "DISK-WRITE-CHECKED"
    ldi64 r11, w_disk_write_checked
    call.l r11
    ret.l

; === DISK-FLUSH-CHECKED ===
d_disk_flush_checked:
    .dq d_disk_write_checked
    .db 18
    .ascii "DISK-FLUSH-CHECKED"
    ldi64 r11, w_disk_flush_checked
    call.l r11
    ret.l

; === DISK-READ-GEN-CHECKED ===
d_disk_read_gen_checked:
    .dq d_disk_flush_checked
    .db 21
    .ascii "DISK-READ-GEN-CHECKED"
    ldi64 r11, w_disk_read_gen_checked
    call.l r11
    ret.l

; === DISK-WRITE-GEN-CHECKED ===
d_disk_write_gen_checked:
    .dq d_disk_read_gen_checked
    .db 22
    .ascii "DISK-WRITE-GEN-CHECKED"
    ldi64 r11, w_disk_write_gen_checked
    call.l r11
    ret.l

; === DISK-FLUSH-GEN-CHECKED ===
d_disk_flush_gen_checked:
    .dq d_disk_write_gen_checked
    .db 22
    .ascii "DISK-FLUSH-GEN-CHECKED"
    ldi64 r11, w_disk_flush_gen_checked
    call.l r11
    ret.l

; === MP64FS-VALID? ===
d_mp64fs_valid:
    .dq d_disk_flush_gen_checked
    .db 13
    .ascii "MP64FS-VALID?"
    ldi r0, 0
    ldi64 r11, 0xFFFF_FF00_0000_0201
    ld.b r1, r11
    andi r1, 0x80
    breq d_mp64fs_valid_result
    mov r9, r2
    lsri r9, 1
    ldi64 r11, mp64fs_validate_at
    call.l r11
d_mp64fs_valid_result:
    subi r14, 8
    str r14, r0
    ret.l

; === TIMER! ===
d_timer_store:
    .dq d_mp64fs_valid
    .db 6
    .ascii "TIMER!"
    ldi64 r11, w_timer_store
    call.l r11
    ret.l

; === TIMER-CTRL! ===
d_timer_ctrl_store:
    .dq d_timer_store
    .db 11
    .ascii "TIMER-CTRL!"
    ldi64 r11, w_timer_ctrl_store
    call.l r11
    ret.l

; === TIMER-ACK ===
d_timer_ack:
    .dq d_timer_ctrl_store
    .db 9
    .ascii "TIMER-ACK"
    ldi64 r11, w_timer_ack
    call.l r11
    ret.l

; === RTC@ ===
d_rtc_fetch:
    .dq d_timer_ack
    .db 4
    .ascii "RTC@"
    ldi64 r11, w_rtc_fetch
    call.l r11
    ret.l

; === MS@ ===
d_ms_fetch:
    .dq d_rtc_fetch
    .db 3
    .ascii "MS@"
    ldi64 r11, w_ms_fetch
    call.l r11
    ret.l

; === EPOCH@ ===
d_epoch_fetch:
    .dq d_ms_fetch
    .db 6
    .ascii "EPOCH@"
    ldi64 r11, w_epoch_fetch
    call.l r11
    ret.l

; === EPOCH! ===
d_epoch_store:
    .dq d_epoch_fetch
    .db 6
    .ascii "EPOCH!"
    ldi64 r11, w_epoch_store
    call.l r11
    ret.l

; === EPOCH-VALID? ===
d_epoch_valid:
    .dq d_epoch_store
    .db 12
    .ascii "EPOCH-VALID?"
    ldi64 r11, w_epoch_valid
    call.l r11
    ret.l

; === RTC! ===
d_rtc_store:
    .dq d_epoch_valid
    .db 4
    .ascii "RTC!"
    ldi64 r11, w_rtc_store
    call.l r11
    ret.l

; === RTC-CTRL! ===
d_rtc_ctrl_store:
    .dq d_rtc_store
    .db 9
    .ascii "RTC-CTRL!"
    ldi64 r11, w_rtc_ctrl_store
    call.l r11
    ret.l

; === RTC-ALARM! ===
d_rtc_alarm_store:
    .dq d_rtc_ctrl_store
    .db 10
    .ascii "RTC-ALARM!"
    ldi64 r11, w_rtc_alarm_store
    call.l r11
    ret.l

; === RTC-ACK ===
d_rtc_ack:
    .dq d_rtc_alarm_store
    .db 7
    .ascii "RTC-ACK"
    ldi64 r11, w_rtc_ack
    call.l r11
    ret.l

; === EI! ===
d_ei:
    .dq d_rtc_ack
    .db 3
    .ascii "EI!"
    ldi64 r11, w_ei
    call.l r11
    ret.l

; === DI! ===
d_di:
    .dq d_ei
    .db 3
    .ascii "DI!"
    ldi64 r11, w_di
    call.l r11
    ret.l

; === ISR! ===
d_isr_store:
    .dq d_di
    .db 4
    .ascii "ISR!"
    ldi64 r11, w_isr_store
    call.l r11
    ret.l

; === \ (backslash comment, IMMEDIATE) ===
d_backslash:
    .dq d_isr_store
    .db 0x81                  ; IMMEDIATE | len 1
    .ascii "\\"
    ldi64 r11, w_backslash
    call.l r11
    ret.l

; === ( (paren comment, IMMEDIATE) ===
d_paren:
    .dq d_backslash
    .db 0x81                  ; IMMEDIATE | len 1
    .ascii "("
    ldi64 r11, w_paren
    call.l r11
    ret.l

; =====================================================================
;  BIOS v0.5 / v1.0 Dictionary Entries
; =====================================================================

; === EXIT (IMMEDIATE) ===
d_exit:
    .dq d_paren
    .db 0x84                  ; IMMEDIATE | len 4
    .ascii "EXIT"
    ldi64 r11, w_exit
    call.l r11
    ret.l

; === >R (IMMEDIATE) ===
d_to_r:
    .dq d_exit
    .db 0x82                  ; IMMEDIATE | len 2
    .ascii ">R"
    ldi64 r11, w_to_r
    call.l r11
    ret.l

; === R> (IMMEDIATE) ===
d_r_from:
    .dq d_to_r
    .db 0x82                  ; IMMEDIATE | len 2
    .ascii "R>"
    ldi64 r11, w_r_from
    call.l r11
    ret.l

; === R@ (IMMEDIATE) ===
d_r_fetch:
    .dq d_r_from
    .db 0x82                  ; IMMEDIATE | len 2
    .ascii "R@"
    ldi64 r11, w_r_fetch
    call.l r11
    ret.l

; === J ===
d_j:
    .dq d_r_fetch
    .db 1
    .ascii "J"
    ldi64 r11, w_j
    call.l r11
    ret.l

; === UNLOOP (IMMEDIATE) ===
d_unloop:
    .dq d_j
    .db 0x86                  ; IMMEDIATE | len 6
    .ascii "UNLOOP"
    ldi64 r11, w_unloop
    call.l r11
    ret.l

; === +LOOP (IMMEDIATE) ===
d_plus_loop:
    .dq d_unloop
    .db 0x85                  ; IMMEDIATE | len 5
    .ascii "+LOOP"
    ldi64 r11, w_plus_loop
    call.l r11
    ret.l

; === AGAIN (IMMEDIATE) ===
d_again:
    .dq d_plus_loop
    .db 0x85                  ; IMMEDIATE | len 5
    .ascii "AGAIN"
    ldi64 r11, w_again
    call.l r11
    ret.l

; === STATE ===
d_state:
    .dq d_again
    .db 5
    .ascii "STATE"
    ldi64 r11, w_state
    call.l r11
    ret.l

; === [ (IMMEDIATE) ===
d_left_bracket:
    .dq d_state
    .db 0x81                  ; IMMEDIATE | len 1
    .ascii "["
    ldi64 r11, w_left_bracket
    call.l r11
    ret.l

; === ] ===
d_right_bracket:
    .dq d_left_bracket
    .db 1
    .ascii "]"
    ldi64 r11, w_right_bracket
    call.l r11
    ret.l

; === LITERAL (IMMEDIATE) ===
d_literal:
    .dq d_right_bracket
    .db 0x87                  ; IMMEDIATE | len 7
    .ascii "LITERAL"
    ldi64 r11, w_literal
    call.l r11
    ret.l

; === IMMEDIATE ===
d_immediate:
    .dq d_literal
    .db 9
    .ascii "IMMEDIATE"
    ldi64 r11, w_immediate
    call.l r11
    ret.l

; === CREATE ===
d_create:
    .dq d_immediate
    .db 6
    .ascii "CREATE"
    ldi64 r11, w_create
    call.l r11
    ret.l

; === S" (IMMEDIATE) ===
d_squote:
    .dq d_create
    .db 0x82                  ; IMMEDIATE | len 2
    .ascii "S\""
    ldi64 r11, w_squote
    call.l r11
    ret.l

; === 0> ===
d_zero_gt:
    .dq d_squote
    .db 2
    .ascii "0>"
    ldi64 r11, w_zero_gt
    call.l r11
    ret.l

; === <> ===
d_not_equal:
    .dq d_zero_gt
    .db 2
    .ascii "<>"
    ldi64 r11, w_not_equal
    call.l r11
    ret.l

; === 0<> ===
d_zero_ne:
    .dq d_not_equal
    .db 3
    .ascii "0<>"
    ldi64 r11, w_zero_ne
    call.l r11
    ret.l

; === ?DUP ===
d_qdup:
    .dq d_zero_ne
    .db 4
    .ascii "?DUP"
    ldi64 r11, w_qdup
    call.l r11
    ret.l

; === MIN ===
d_min:
    .dq d_qdup
    .db 3
    .ascii "MIN"
    ldi64 r11, w_min
    call.l r11
    ret.l

; === MAX ===
d_max:
    .dq d_min
    .db 3
    .ascii "MAX"
    ldi64 r11, w_max
    call.l r11
    ret.l

; === CELLS ===
d_cells:
    .dq d_max
    .db 5
    .ascii "CELLS"
    ldi64 r11, w_cells
    call.l r11
    ret.l

; === CELL+ ===
d_cell_plus:
    .dq d_cells
    .db 5
    .ascii "CELL+"
    ldi64 r11, w_cell_plus
    call.l r11
    ret.l

; === +! ===
d_plus_store:
    .dq d_cell_plus
    .db 2
    .ascii "+!"
    ldi64 r11, w_plus_store
    call.l r11
    ret.l

; === 2* ===
d_two_star:
    .dq d_plus_store
    .db 2
    .ascii "2*"
    ldi64 r11, w_two_star
    call.l r11
    ret.l

; === CMOVE ===
d_cmove:
    .dq d_two_star
    .db 5
    .ascii "CMOVE"
    ldi64 r11, w_cmove
    call.l r11
    ret.l

; === CMOVE> ===
d_cmove_up:
    .dq d_cmove
    .db 6
    .ascii "CMOVE>"
    ldi64 r11, w_cmove_up
    call.l r11
    ret.l

; === -ROT ===
d_neg_rot:
    .dq d_cmove_up
    .db 4
    .ascii "-ROT"
    ldi64 r11, w_neg_rot
    call.l r11
    ret.l

; === BL ===
d_bl:
    .dq d_neg_rot
    .db 2
    .ascii "BL"
    ldi64 r11, w_bl
    call.l r11
    ret.l

; === TRUE ===
d_true:
    .dq d_bl
    .db 4
    .ascii "TRUE"
    ldi64 r11, w_true
    call.l r11
    ret.l

; === FALSE ===
d_false:
    .dq d_true
    .db 5
    .ascii "FALSE"
    ldi64 r11, w_false
    call.l r11
    ret.l

; === WORD ===
d_word:
    .dq d_false
    .db 4
    .ascii "WORD"
    ldi64 r11, w_word_forth
    call.l r11
    ret.l

; === LATEST ===
d_latest:
    .dq d_word
    .db 6
    .ascii "LATEST"
    ldi64 r1, var_latest
    ldn r1, r1
    subi r14, 8
    str r14, r1
    ret.l

; === 2OVER ===
d_2over:
    .dq d_latest
    .db 5
    .ascii "2OVER"
    ldi64 r11, w_2over
    call.l r11
    ret.l

; === 2SWAP ===
d_2swap:
    .dq d_2over
    .db 5
    .ascii "2SWAP"
    ldi64 r11, w_2swap
    call.l r11
    ret.l

; === 2ROT ===
d_2rot:
    .dq d_2swap
    .db 4
    .ascii "2ROT"
    ldi64 r11, w_2rot
    call.l r11
    ret.l

; === >= ===
d_gte:
    .dq d_2rot
    .db 2
    .ascii ">="
    ldi64 r11, w_gte
    call.l r11
    ret.l

; === <= ===
d_lte:
    .dq d_gte
    .db 2
    .ascii "<="
    ldi64 r11, w_lte
    call.l r11
    ret.l

; === U< ===
d_u_lt:
    .dq d_lte
    .db 2
    .ascii "U<"
    ldi64 r11, w_u_lt
    call.l r11
    ret.l

; === U> ===
d_u_gt:
    .dq d_u_lt
    .db 2
    .ascii "U>"
    ldi64 r11, w_u_gt
    call.l r11
    ret.l

; === OFF ===
d_off:
    .dq d_u_gt
    .db 3
    .ascii "OFF"
    ldi64 r11, w_off
    call.l r11
    ret.l

; === W@ ===
d_wfetch:
    .dq d_off
    .db 2
    .ascii "W@"
    ldi64 r11, w_wfetch
    call.l r11
    ret.l

; === W! ===
d_wstore:
    .dq d_wfetch
    .db 2
    .ascii "W!"
    ldi64 r11, w_wstore
    call.l r11
    ret.l

; === L@ ===
d_lfetch:
    .dq d_wstore
    .db 2
    .ascii "L@"
    ldi64 r11, w_lfetch
    call.l r11
    ret.l

; === L! ===
d_lstore:
    .dq d_lfetch
    .db 2
    .ascii "L!"
    ldi64 r11, w_lstore
    call.l r11
    ret.l

; === .ZSTR ===
d_zstr:
    .dq d_lstore
    .db 5
    .ascii ".ZSTR"
    ldi64 r11, w_zstr
    call.l r11
    ret.l

; === UCHAR ===
d_uchar:
    .dq d_zstr
    .db 5
    .ascii "UCHAR"
    ldi64 r11, w_uchar
    call.l r11
    ret.l

; === TALIGN ===
d_talign:
    .dq d_uchar
    .db 6
    .ascii "TALIGN"
    ldi64 r11, w_talign
    call.l r11
    ret.l

; === ABORT ===
d_abort:
    .dq d_talign
    .db 5
    .ascii "ABORT"
    ldi64 r11, w_abort
    call.l r11
    ret.l

; === ABORT" === (IMMEDIATE)
d_abort_quote:
    .dq d_abort
    .db 0x86
    .ascii "ABORT\""
    ldi64 r11, w_abort_quote
    call.l r11
    ret.l

; === LEAVE === (IMMEDIATE)
d_leave:
    .dq d_abort_quote
    .db 0x85
    .ascii "LEAVE"
    ldi64 r11, w_leave
    call.l r11
    ret.l

; === 2/ ===
d_two_slash:
    .dq d_leave
    .db 2
    .ascii "2/"
    ldi64 r11, w_two_slash
    call.l r11
    ret.l

; === COUNT ===
d_count:
    .dq d_two_slash
    .db 5
    .ascii "COUNT"
    ldi64 r11, w_count
    call.l r11
    ret.l

; === MOVE ===
d_move:
    .dq d_count
    .db 4
    .ascii "MOVE"
    ldi64 r11, w_move
    call.l r11
    ret.l

; === WITHIN ===
d_within:
    .dq d_move
    .db 6
    .ascii "WITHIN"
    ldi64 r11, w_within
    call.l r11
    ret.l

; === FIND ===
d_find:
    .dq d_within
    .db 4
    .ascii "FIND"
    ldi64 r11, w_find_forth
    call.l r11
    ret.l

; === SOURCE ===
d_source:
    .dq d_find
    .db 6
    .ascii "SOURCE"
    ldi64 r11, w_source
    call.l r11
    ret.l

; === >IN ===
d_to_in:
    .dq d_source
    .db 3
    .ascii ">IN"
    ldi64 r11, w_to_in
    call.l r11
    ret.l

; === EVALUATE ===
d_evaluate:
    .dq d_to_in
    .db 8
    .ascii "EVALUATE"
    ldi64 r11, w_evaluate
    call.l r11
    ret.l

; === EVALUATE-CHECKED ===
d_evaluate_checked:
    .dq d_evaluate
    .db 16
    .ascii "EVALUATE-CHECKED"
    ldi64 r11, w_evaluate_checked
    call.l r11
    ret.l

; === EVALUATE-FINISH ===
d_evaluate_finish:
    .dq d_evaluate_checked
    .db 15
    .ascii "EVALUATE-FINISH"
    ldi64 r11, w_evaluate_finish
    call.l r11
    ret.l

; === EVALUATOR-RESET ===
d_evaluator_reset:
    .dq d_evaluate_finish
    .db 15
    .ascii "EVALUATOR-RESET"
    ldi64 r11, w_evaluator_reset
    call.l r11
    ret.l

; === EVALUATOR-UNWIND ===
d_evaluator_unwind:
    .dq d_evaluator_reset
    .db 16
    .ascii "EVALUATOR-UNWIND"
    ldi64 r11, w_evaluator_unwind
    call.l r11
    ret.l

; === EVAL-STATUS ===
d_eval_status:
    .dq d_evaluator_unwind
    .db 11
    .ascii "EVAL-STATUS"
    ldi64 r11, w_eval_status
    call.l r11
    ret.l

; === EVAL-LINE ===
d_eval_line:
    .dq d_eval_status
    .db 9
    .ascii "EVAL-LINE"
    ldi64 r11, w_eval_line
    call.l r11
    ret.l

; === EVAL-COLUMN ===
d_eval_column:
    .dq d_eval_line
    .db 11
    .ascii "EVAL-COLUMN"
    ldi64 r11, w_eval_column
    call.l r11
    ret.l

; === EVAL-DEPTH ===
d_eval_depth:
    .dq d_eval_column
    .db 10
    .ascii "EVAL-DEPTH"
    ldi64 r11, w_eval_depth
    call.l r11
    ret.l

; === EVAL-THROW ===
d_eval_throw:
    .dq d_eval_depth
    .db 10
    .ascii "EVAL-THROW"
    ldi64 r11, w_eval_throw
    call.l r11
    ret.l

; === EVAL-TOKEN ===
d_eval_token:
    .dq d_eval_throw
    .db 10
    .ascii "EVAL-TOKEN"
    ldi64 r11, w_eval_token
    call.l r11
    ret.l

; === COMPARE ===
d_compare:
    .dq d_eval_token
    .db 7
    .ascii "COMPARE"
    ldi64 r11, w_compare
    call.l r11
    ret.l

; === CHAR ===
d_char:
    .dq d_compare
    .db 4
    .ascii "CHAR"
    ldi64 r11, w_char
    call.l r11
    ret.l

; === [CHAR] === (IMMEDIATE)
d_bracket_char:
    .dq d_char
    .db 0x86
    .ascii "[CHAR]"
    ldi64 r11, w_bracket_char
    call.l r11
    ret.l

; === RECURSE === (IMMEDIATE)
d_recurse:
    .dq d_bracket_char
    .db 0x87
    .ascii "RECURSE"
    ldi64 r11, w_recurse
    call.l r11
    ret.l

; === VALUE ===
d_value:
    .dq d_recurse
    .db 5
    .ascii "VALUE"
    ldi64 r11, w_value
    call.l r11
    ret.l

; === TO === (IMMEDIATE)
d_to:
    .dq d_value
    .db 0x82
    .ascii "TO"
    ldi64 r11, w_to
    call.l r11
    ret.l

; === POSTPONE === (IMMEDIATE)
d_postpone:
    .dq d_to
    .db 0x88
    .ascii "POSTPONE"
    ldi64 r11, w_postpone
    call.l r11
    ret.l

; === 2>R === (IMMEDIATE)
d_2to_r:
    .dq d_postpone
    .db 0x83
    .ascii "2>R"
    ldi64 r11, w_2to_r
    call.l r11
    ret.l

; === 2R> === (IMMEDIATE)
d_2r_from:
    .dq d_2to_r
    .db 0x83
    .ascii "2R>"
    ldi64 r11, w_2r_from
    call.l r11
    ret.l

; === 2R@ === (IMMEDIATE)
d_2r_fetch:
    .dq d_2r_from
    .db 0x83
    .ascii "2R@"
    ldi64 r11, w_2r_fetch
    call.l r11
    ret.l

; === DOES> === (IMMEDIATE)
d_does:
    .dq d_2r_fetch
    .db 0x85
    .ascii "DOES>"
    ldi64 r11, w_does
    call.l r11
    ret.l

; === >NUMBER ===
d_to_number:
    .dq d_does
    .db 7
    .ascii ">NUMBER"
    ldi64 r11, w_to_number
    call.l r11
    ret.l

; === QUIT ===
d_quit:
    .dq d_to_number
    .db 4
    .ascii "QUIT"
    ldi64 r11, w_quit
    call.l r11
    ret.l

; === FSLOAD ===
d_fsload:
    .dq d_quit
    .db 6
    .ascii "FSLOAD"
    ldi64 r11, w_fsload
    call.l r11
    ret.l

; === COREID ===
d_coreid:
    .dq d_fsload
    .db 6
    .ascii "COREID"
    ldi64 r11, w_coreid
    call.l r11
    ret.l

; === NCORES ===
d_ncores:
    .dq d_coreid
    .db 6
    .ascii "NCORES"
    ldi64 r11, w_ncores
    call.l r11
    ret.l

; === IPI-SEND ===
d_ipi_send:
    .dq d_ncores
    .db 8
    .ascii "IPI-SEND"
    ldi64 r11, w_ipi_send
    call.l r11
    ret.l

; === IPI-STATUS ===
d_ipi_status:
    .dq d_ipi_send
    .db 10
    .ascii "IPI-STATUS"
    ldi64 r11, w_ipi_status
    call.l r11
    ret.l

; === IPI-ACK ===
d_ipi_ack:
    .dq d_ipi_status
    .db 7
    .ascii "IPI-ACK"
    ldi64 r11, w_ipi_ack
    call.l r11
    ret.l

; === MBOX! ===
d_mbox_store:
    .dq d_ipi_ack
    .db 5
    .ascii "MBOX!"
    ldi64 r11, w_mbox_store
    call.l r11
    ret.l

; === MBOX@ ===
d_mbox_fetch:
    .dq d_mbox_store
    .db 5
    .ascii "MBOX@"
    ldi64 r11, w_mbox_fetch
    call.l r11
    ret.l

; === SPIN@ ===
d_spin_fetch:
    .dq d_mbox_fetch
    .db 5
    .ascii "SPIN@"
    ldi64 r11, w_spin_fetch
    call.l r11
    ret.l

; === SPIN! ===
d_spin_release:
    .dq d_spin_fetch
    .db 5
    .ascii "SPIN!"
    ldi64 r11, w_spin_release
    call.l r11
    ret.l

; === WAKE-CORE ===
d_wake_core:
    .dq d_spin_release
    .db 9
    .ascii "WAKE-CORE"
    ldi64 r11, w_wake_core
    call.l r11
    ret.l

; === CORE-STATUS ===
d_core_status:
    .dq d_wake_core
    .db 11
    .ascii "CORE-STATUS"
    ldi64 r11, w_core_status
    call.l r11
    ret.l

; === PERF-CYCLES ===
d_perf_cycles:
    .dq d_core_status
    .db 11
    .ascii "PERF-CYCLES"
    ldi64 r11, w_perf_cycles
    call.l r11
    ret.l

; === PERF-STALLS ===
d_perf_stalls:
    .dq d_perf_cycles
    .db 11
    .ascii "PERF-STALLS"
    ldi64 r11, w_perf_stalls
    call.l r11
    ret.l

; === PERF-TILEOPS ===
d_perf_tileops:
    .dq d_perf_stalls
    .db 12
    .ascii "PERF-TILEOPS"
    ldi64 r11, w_perf_tileops
    call.l r11
    ret.l

; === PERF-EXTMEM ===
d_perf_extmem:
    .dq d_perf_tileops
    .db 11
    .ascii "PERF-EXTMEM"
    ldi64 r11, w_perf_extmem
    call.l r11
    ret.l

; === PERF-RESET ===
d_perf_reset:
    .dq d_perf_extmem
    .db 10
    .ascii "PERF-RESET"
    ldi64 r11, w_perf_reset
    call.l r11
    ret.l

; === CRC-MODE! ===
d_crc_mode_store:
    .dq d_perf_reset
    .db 9
    .ascii "CRC-MODE!"
    ldi64 r11, w_crc_mode_store
    call.l r11
    ret.l

; === CRC-INIT! ===
d_crc_init_store:
    .dq d_crc_mode_store
    .db 9
    .ascii "CRC-INIT!"
    ldi64 r11, w_crc_init_store
    call.l r11
    ret.l

; === CRC-FEED ===
d_crc_feed:
    .dq d_crc_init_store
    .db 8
    .ascii "CRC-FEED"
    ldi64 r11, w_crc_feed
    call.l r11
    ret.l

; === CRC@ ===
d_crc_fetch:
    .dq d_crc_feed
    .db 4
    .ascii "CRC@"
    ldi64 r11, w_crc_fetch
    call.l r11
    ret.l

; === CRC-RESET ===
d_crc_reset:
    .dq d_crc_fetch
    .db 9
    .ascii "CRC-RESET"
    ldi64 r11, w_crc_reset
    call.l r11
    ret.l

; === AES-KEY! ===
d_aes_key_store:
    .dq d_crc_reset
    .db 8
    .ascii "AES-KEY!"
    ldi64 r11, w_aes_key_store
    call.l r11
    ret.l

; === AES-IV! ===
d_aes_iv_store:
    .dq d_aes_key_store
    .db 7
    .ascii "AES-IV!"
    ldi64 r11, w_aes_iv_store
    call.l r11
    ret.l

; === AES-AAD-LEN! ===
d_aes_aad_len_store:
    .dq d_aes_iv_store
    .db 12
    .ascii "AES-AAD-LEN!"
    ldi64 r11, w_aes_aad_len_store
    call.l r11
    ret.l

; === AES-DATA-LEN! ===
d_aes_data_len_store:
    .dq d_aes_aad_len_store
    .db 13
    .ascii "AES-DATA-LEN!"
    ldi64 r11, w_aes_data_len_store
    call.l r11
    ret.l

; === AES-CMD! ===
d_aes_cmd_store:
    .dq d_aes_data_len_store
    .db 8
    .ascii "AES-CMD!"
    ldi64 r11, w_aes_cmd_store
    call.l r11
    ret.l

; === AES-STATUS@ ===
d_aes_status_fetch:
    .dq d_aes_cmd_store
    .db 11
    .ascii "AES-STATUS@"
    ldi64 r11, w_aes_status_fetch
    call.l r11
    ret.l

; === AES-KEY-MODE! ===
d_aes_key_mode_store:
    .dq d_aes_status_fetch
    .db 13
    .ascii "AES-KEY-MODE!"
    ldi64 r11, w_aes_key_mode_store
    call.l r11
    ret.l

; === AES-DIN! ===
d_aes_din_store:
    .dq d_aes_key_mode_store
    .db 8
    .ascii "AES-DIN!"
    ldi64 r11, w_aes_din_store
    call.l r11
    ret.l

; === AES-DOUT@ ===
d_aes_dout_fetch:
    .dq d_aes_din_store
    .db 9
    .ascii "AES-DOUT@"
    ldi64 r11, w_aes_dout_fetch
    call.l r11
    ret.l

; === AES-TAG@ ===
d_aes_tag_fetch:
    .dq d_aes_dout_fetch
    .db 8
    .ascii "AES-TAG@"
    ldi64 r11, w_aes_tag_fetch
    call.l r11
    ret.l

; === AES-TAG! ===
d_aes_tag_store:
    .dq d_aes_tag_fetch
    .db 8
    .ascii "AES-TAG!"
    ldi64 r11, w_aes_tag_store
    call.l r11
    ret.l

; === SHA3-BEGIN ===
d_sha3_begin:
    .dq d_aes_tag_store
    .db 10
    .ascii "SHA3-BEGIN"
    ldi64 r11, w_sha3_begin
    call.l r11
    ret.l

; === SHA3-UPDATE ===
d_sha3_update:
    .dq d_sha3_begin
    .db 11
    .ascii "SHA3-UPDATE"
    ldi64 r11, w_sha3_update
    call.l r11
    ret.l

; === SHA3-FINAL ===
d_sha3_final:
    .dq d_sha3_update
    .db 10
    .ascii "SHA3-FINAL"
    ldi64 r11, w_sha3_final
    call.l r11
    ret.l

; === SHA3-STATUS@ ===
d_sha3_status_fetch:
    .dq d_sha3_final
    .db 12
    .ascii "SHA3-STATUS@"
    ldi64 r11, w_sha3_status_fetch
    call.l r11
    ret.l

; === SHAKE-FINAL ===
d_shake_final:
    .dq d_sha3_status_fetch
    .db 11
    .ascii "SHAKE-FINAL"
    ldi64 r11, w_shake_final
    call.l r11
    ret.l

; === SHA3-MODE@ ===
d_sha3_mode_fetch:
    .dq d_shake_final
    .db 10
    .ascii "SHA3-MODE@"
    ldi64 r11, w_sha3_mode_fetch
    call.l r11
    ret.l

; === SHAKE-READ ===
d_shake_read:
    .dq d_sha3_mode_fetch
    .db 10
    .ascii "SHAKE-READ"
    ldi64 r11, w_shake_read
    call.l r11
    ret.l

; === SHA3-CLEAR ===
d_sha3_clear:
    .dq d_shake_read
    .db 10
    .ascii "SHA3-CLEAR"
    ldi64 r11, w_sha3_clear
    call.l r11
    ret.l

; === KECCAK-F1600 ===
d_keccak_f1600:
    .dq d_sha3_clear
    .db 12
    .ascii "KECCAK-F1600"
    ldi64 r11, w_keccak_f1600
    call.l r11
    ret.l

; === SHA256-INIT ===
d_sha256_init:
    .dq d_keccak_f1600
    .db 11
    .ascii "SHA256-INIT"
    ldi64 r11, w_sha256_init
    call.l r11
    ret.l

; === SHA256-UPDATE ===
d_sha256_update:
    .dq d_sha256_init
    .db 13
    .ascii "SHA256-UPDATE"
    ldi64 r11, w_sha256_update
    call.l r11
    ret.l

; === SHA256-FINAL ===
d_sha256_final:
    .dq d_sha256_update
    .db 12
    .ascii "SHA256-FINAL"
    ldi64 r11, w_sha256_final
    call.l r11
    ret.l

; === SHA256-CLEAR ===
d_sha256_clear:
    .dq d_sha256_final
    .db 12
    .ascii "SHA256-CLEAR"
    ldi64 r11, w_sha256_clear
    call.l r11
    ret.l

; === RANDOM ===
d_random:
    .dq d_sha256_clear
    .db 6
    .ascii "RANDOM"
    ldi64 r11, w_random
    call.l r11
    ret.l

; === RANDOM8 ===
d_random8:
    .dq d_random
    .db 7
    .ascii "RANDOM8"
    ldi64 r11, w_random8
    call.l r11
    ret.l

; === SEED-RNG ===
d_seed_rng:
    .dq d_random8
    .db 8
    .ascii "SEED-RNG"
    ldi64 r11, w_seed_rng
    call.l r11
    ret.l

; === X25519-SCALAR! ===
d_x25519_scalar_store:
    .dq d_seed_rng
    .db 14
    .ascii "X25519-SCALAR!"
    ldi64 r11, w_x25519_scalar_store
    call.l r11
    ret.l

; === X25519-POINT! ===
d_x25519_point_store:
    .dq d_x25519_scalar_store
    .db 13
    .ascii "X25519-POINT!"
    ldi64 r11, w_x25519_point_store
    call.l r11
    ret.l

; === X25519-GO ===
d_x25519_go:
    .dq d_x25519_point_store
    .db 9
    .ascii "X25519-GO"
    ldi64 r11, w_x25519_go
    call.l r11
    ret.l

; === X25519-STATUS@ ===
d_x25519_status:
    .dq d_x25519_go
    .db 14
    .ascii "X25519-STATUS@"
    ldi64 r11, w_x25519_status
    call.l r11
    ret.l

; === X25519-RESULT@ ===
d_x25519_result_fetch:
    .dq d_x25519_status
    .db 14
    .ascii "X25519-RESULT@"
    ldi64 r11, w_x25519_result_fetch
    call.l r11
    ret.l

; === X25519-WAIT ===
d_x25519_wait:
    .dq d_x25519_result_fetch
    .db 11
    .ascii "X25519-WAIT"
    ldi64 r11, w_x25519_wait
    call.l r11
    ret.l

; === GF-A! ===
d_gf_a_store:
    .dq d_x25519_wait
    .db 5
    .ascii "GF-A!"
    ldi64 r11, w_gf_a_store
    call.l r11
    ret.l

; === GF-R@ ===
d_gf_r_fetch:
    .dq d_gf_a_store
    .db 5
    .ascii "GF-R@"
    ldi64 r11, w_gf_r_fetch
    call.l r11
    ret.l

; === GF-PRIME ===
d_gf_prime:
    .dq d_gf_r_fetch
    .db 8
    .ascii "GF-PRIME"
    ldi64 r11, w_gf_prime
    call.l r11
    ret.l

; === LOAD-PRIME ===
d_load_prime:
    .dq d_gf_prime
    .db 10
    .ascii "LOAD-PRIME"
    ldi64 r11, w_load_prime_isa
    call.l r11
    ret.l

; === FADD ===
d_fadd:
    .dq d_load_prime
    .db 4
    .ascii "FADD"
    ldi64 r11, w_fadd
    call.l r11
    ret.l

; === FSUB ===
d_fsub:
    .dq d_fadd
    .db 4
    .ascii "FSUB"
    ldi64 r11, w_fsub
    call.l r11
    ret.l

; === FMUL ===
d_fmul:
    .dq d_fsub
    .db 4
    .ascii "FMUL"
    ldi64 r11, w_fmul
    call.l r11
    ret.l

; === FSQR ===
d_fsqr:
    .dq d_fmul
    .db 4
    .ascii "FSQR"
    ldi64 r11, w_fsqr
    call.l r11
    ret.l

; === FINV ===
d_finv:
    .dq d_fsqr
    .db 4
    .ascii "FINV"
    ldi64 r11, w_finv
    call.l r11
    ret.l

; === FPOW ===
d_fpow:
    .dq d_finv
    .db 4
    .ascii "FPOW"
    ldi64 r11, w_fpow
    call.l r11
    ret.l

; === FMUL-RAW ===
d_fmul_raw:
    .dq d_fpow
    .db 8
    .ascii "FMUL-RAW"
    ldi64 r11, w_fmul_raw
    call.l r11
    ret.l

; === FCMOV ===
d_fcmov:
    .dq d_fmul_raw
    .db 5
    .ascii "FCMOV"
    ldi64 r11, w_fcmov
    call.l r11
    ret.l

; === FCEQ ===
d_fceq:
    .dq d_fcmov
    .db 4
    .ascii "FCEQ"
    ldi64 r11, w_fceq
    call.l r11
    ret.l

; === FMAC ===
d_fmac:
    .dq d_fceq
    .db 4
    .ascii "FMAC"
    ldi64 r11, w_fmac
    call.l r11
    ret.l

; === FMUL-ADD-RAW ===
d_fmul_add_raw:
    .dq d_fmac
    .db 12
    .ascii "FMUL-ADD-RAW"
    ldi64 r11, w_fmul_add_raw
    call.l r11
    ret.l

; === NTT-SETQ ===
d_ntt_setq:
    .dq d_fmul_add_raw
    .db 8
    .ascii "NTT-SETQ"
    ldi64 r11, w_ntt_setq
    call.l r11
    ret.l

; === NTT-IDX! ===
d_ntt_idx_store:
    .dq d_ntt_setq
    .db 8
    .ascii "NTT-IDX!"
    ldi64 r11, w_ntt_idx_store
    call.l r11
    ret.l

; === NTT-LOAD ===
d_ntt_load:
    .dq d_ntt_idx_store
    .db 8
    .ascii "NTT-LOAD"
    ldi64 r11, w_ntt_load
    call.l r11
    ret.l

; === NTT-STORE ===
d_ntt_store:
    .dq d_ntt_load
    .db 9
    .ascii "NTT-STORE"
    ldi64 r11, w_ntt_store
    call.l r11
    ret.l

; === NTT-FWD ===
d_ntt_fwd:
    .dq d_ntt_store
    .db 7
    .ascii "NTT-FWD"
    ldi64 r11, w_ntt_fwd
    call.l r11
    ret.l

; === NTT-INV ===
d_ntt_inv:
    .dq d_ntt_fwd
    .db 7
    .ascii "NTT-INV"
    ldi64 r11, w_ntt_inv
    call.l r11
    ret.l

; === NTT-PMUL ===
d_ntt_pmul:
    .dq d_ntt_inv
    .db 8
    .ascii "NTT-PMUL"
    ldi64 r11, w_ntt_pmul
    call.l r11
    ret.l

; === NTT-PADD ===
d_ntt_padd:
    .dq d_ntt_pmul
    .db 8
    .ascii "NTT-PADD"
    ldi64 r11, w_ntt_padd
    call.l r11
    ret.l

; === NTT-STATUS@ ===
d_ntt_status:
    .dq d_ntt_padd
    .db 11
    .ascii "NTT-STATUS@"
    ldi64 r11, w_ntt_status
    call.l r11
    ret.l

; === NTT-WAIT ===
d_ntt_wait:
    .dq d_ntt_status
    .db 8
    .ascii "NTT-WAIT"
    ldi64 r11, w_ntt_wait
    call.l r11
    ret.l

; === KEM-SEL! ===
d_kem_sel_store:
    .dq d_ntt_wait
    .db 8
    .ascii "KEM-SEL!"
    ldi64 r11, w_kem_sel_store
    call.l r11
    ret.l

; === KEM-LOAD ===
d_kem_load:
    .dq d_kem_sel_store
    .db 8
    .ascii "KEM-LOAD"
    ldi64 r11, w_kem_load
    call.l r11
    ret.l

; === KEM-STORE ===
d_kem_store:
    .dq d_kem_load
    .db 9
    .ascii "KEM-STORE"
    ldi64 r11, w_kem_store
    call.l r11
    ret.l

; === KEM-KEYGEN ===
d_kem_keygen:
    .dq d_kem_store
    .db 10
    .ascii "KEM-KEYGEN"
    ldi64 r11, w_kem_keygen
    call.l r11
    ret.l

; === KEM-ENCAPS ===
d_kem_encaps:
    .dq d_kem_keygen
    .db 10
    .ascii "KEM-ENCAPS"
    ldi64 r11, w_kem_encaps
    call.l r11
    ret.l

; === KEM-DECAPS ===
d_kem_decaps:
    .dq d_kem_encaps
    .db 10
    .ascii "KEM-DECAPS"
    ldi64 r11, w_kem_decaps
    call.l r11
    ret.l

; === KEM-STATUS@ ===
d_kem_status:
    .dq d_kem_decaps
    .db 11
    .ascii "KEM-STATUS@"
    ldi64 r11, w_kem_status
    call.l r11
    ret.l

; === BUS-ERR@ ===
d_bus_err_fetch:
    .dq d_kem_status
    .db 8
    .ascii "BUS-ERR@"
    ldi64 r11, w_bus_err_fetch
    call.l r11
    ret.l

; === BUS-ERR-CLR ===
d_bus_err_clr:
    .dq d_bus_err_fetch
    .db 11
    .ascii "BUS-ERR-CLR"
    ldi64 r11, w_bus_err_clr
    call.l r11
    ret.l

; === BIST-FULL ===
d_bist_full:
    .dq d_bus_err_clr
    .db 9
    .ascii "BIST-FULL"
    ldi64 r11, w_bist_full
    call.l r11
    ret.l

; === BIST-QUICK ===
d_bist_quick:
    .dq d_bist_full
    .db 10
    .ascii "BIST-QUICK"
    ldi64 r11, w_bist_quick
    call.l r11
    ret.l

; === BIST-STATUS ===
d_bist_status:
    .dq d_bist_quick
    .db 11
    .ascii "BIST-STATUS"
    ldi64 r11, w_bist_status
    call.l r11
    ret.l

; === BIST-FAIL-ADDR ===
d_bist_fail_addr:
    .dq d_bist_status
    .db 14
    .ascii "BIST-FAIL-ADDR"
    ldi64 r11, w_bist_fail_addr
    call.l r11
    ret.l

; === BIST-FAIL-DATA ===
d_bist_fail_data:
    .dq d_bist_fail_addr
    .db 14
    .ascii "BIST-FAIL-DATA"
    ldi64 r11, w_bist_fail_data
    call.l r11
    ret.l

; === TILE-TEST ===
d_tile_test:
    .dq d_bist_fail_data
    .db 9
    .ascii "TILE-TEST"
    ldi64 r11, w_tile_test
    call.l r11
    ret.l

; === TILE-TEST@ ===
d_tile_test_fetch:
    .dq d_tile_test
    .db 10
    .ascii "TILE-TEST@"
    ldi64 r11, w_tile_test_fetch
    call.l r11
    ret.l

; === TILE-DETAIL@ ===
d_tile_detail_fetch:
    .dq d_tile_test_fetch
    .db 12
    .ascii "TILE-DETAIL@"
    ldi64 r11, w_tile_detail_fetch
    call.l r11
    ret.l

; === TSTRIDE-R! ( n -- ) ===
d_tstride_r:
    .dq d_tile_detail_fetch
    .db 10
    .ascii "TSTRIDE-R!"
    ldn r0, r14
    addi r14, 8
    csrw 0x40, r0
    ret.l

; === TSTRIDE-R@ ( -- n ) ===
d_tstride_r_fetch:
    .dq d_tstride_r
    .db 10
    .ascii "TSTRIDE-R@"
    csrr r0, 0x40
    subi r14, 8
    str r14, r0
    ret.l

; === TTILE-H! ( n -- ) ===
d_ttile_h:
    .dq d_tstride_r_fetch
    .db 8
    .ascii "TTILE-H!"
    ldn r0, r14
    addi r14, 8
    csrw 0x42, r0
    ret.l

; === TTILE-W! ( n -- ) ===
d_ttile_w:
    .dq d_ttile_h
    .db 8
    .ascii "TTILE-W!"
    ldn r0, r14
    addi r14, 8
    csrw 0x43, r0
    ret.l

; === TLOAD2D ( -- ) ===
d_tload2d:
    .dq d_ttile_w
    .db 7
    .ascii "TLOAD2D"
    t.load2d
    ret.l

; === TSTORE2D ( -- ) ===
d_tstore2d:
    .dq d_tload2d
    .db 8
    .ascii "TSTORE2D"
    t.store2d
    ret.l

; === FP16-MODE ( -- ) set TMODE to fp16 (EW=4) ===
d_fp16_mode:
    .dq d_tstore2d
    .db 9
    .ascii "FP16-MODE"
    ldi r0, 4
    csrw 0x14, r0
    ret.l

; === BF16-MODE ( -- ) set TMODE to bf16 (EW=5) ===
d_bf16_mode:
    .dq d_fp16_mode
    .db 9
    .ascii "BF16-MODE"
    ldi r0, 5
    csrw 0x14, r0
    ret.l

; === FP32-MODE ( -- ) set TMODE to fp32 (EW=6) ===
d_fp32_mode:
    .dq d_bf16_mode
    .db 9
    .ascii "FP32-MODE"
    ldi r0, 6
    csrw 0x14, r0
    ret.l

; === FP64-MODE ( -- ) set TMODE to fp64 (EW=7) ===
d_fp64_mode:
    .dq d_fp32_mode
    .db 9
    .ascii "FP64-MODE"
    ldi r0, 7
    csrw 0x14, r0
    ret.l

; === TCVT ( ew -- ) ===
d_tcvt:
    .dq d_fp64_mode
    .db 4
    .ascii "TCVT"
    ldi64 r11, w_tcvt
    call.l r11
    ret.l

; === TCMP ( pred -- ) ===
d_tcmp:
    .dq d_tcvt
    .db 4
    .ascii "TCMP"
    ldi64 r11, w_tcmp
    call.l r11
    ret.l

; === TVSEL ( -- ) ===
d_tvsel:
    .dq d_tcmp
    .db 5
    .ascii "TVSEL"
    ldi64 r11, w_tvsel
    call.l r11
    ret.l

; === TDIV ( -- ) [TDST] <- RN([TSRC0] / [TSRC1]) per float lane ===
d_tdiv:
    .dq d_tvsel
    .db 4
    .ascii "TDIV"
    t.div
    ret.l

; === TSQRT ( -- ) [TDST] <- RN(sqrt([TSRC0])) per float lane ===
d_tsqrt:
    .dq d_tdiv
    .db 5
    .ascii "TSQRT"
    t.sqrt
    ret.l

; === Scalar floating-point words (docs/floating-point.md §11) ===
; FP32 values live in the low 32 bits of a cell.  Arithmetic words and the
; integer-to-float conversions round with FPCSR.RM; flags are -1 or 0.

; === FPCSR@ ( -- u ) ===
d_fpcsrfetch:
    .dq d_tsqrt
    .db 6
    .ascii "FPCSR@"
    csrr r0, 0x0D
    subi r14, 8
    str r14, r0
    ret.l

; === FPCSR! ( u -- ) ===
d_fpcsrstore:
    .dq d_fpcsrfetch
    .db 6
    .ascii "FPCSR!"
    ldn r0, r14
    addi r14, 8
    csrw 0x0D, r0
    ret.l

; === F32+ ( r1 r2 -- r3 ) ===
d_f32plus:
    .dq d_fpcsrstore
    .db 4
    .ascii "F32+"
    ldn r1, r14
    addi r14, 8
    ldn r0, r14
    fadd.s r0, r1
    str r14, r0
    ret.l

; === F32- ( r1 r2 -- r3 ) ===
d_f32minus:
    .dq d_f32plus
    .db 4
    .ascii "F32-"
    ldn r1, r14
    addi r14, 8
    ldn r0, r14
    fsub.s r0, r1
    str r14, r0
    ret.l

; === F32* ( r1 r2 -- r3 ) ===
d_f32star:
    .dq d_f32minus
    .db 4
    .ascii "F32*"
    ldn r1, r14
    addi r14, 8
    ldn r0, r14
    fmul.s r0, r1
    str r14, r0
    ret.l

; === F32/ ( r1 r2 -- r3 ) ===
d_f32slash:
    .dq d_f32star
    .db 4
    .ascii "F32/"
    ldn r1, r14
    addi r14, 8
    ldn r0, r14
    fdiv.s r0, r1
    str r14, r0
    ret.l

; === F32SQRT ( r -- r ) ===
d_f32sqrt:
    .dq d_f32slash
    .db 7
    .ascii "F32SQRT"
    ldn r0, r14
    fsqrt.s r0, r0
    str r14, r0
    ret.l

; === F32FMA ( a b c -- a*b+c ) ===
d_f32fma:
    .dq d_f32sqrt
    .db 6
    .ascii "F32FMA"
    ldn r0, r14
    addi r14, 8
    ldn r7, r14
    addi r14, 8
    ldn r1, r14
    fma.s r0, r1, r7
    str r14, r0
    ret.l

; === F32MIN ( r1 r2 -- r3 ) ===
d_f32min:
    .dq d_f32fma
    .db 6
    .ascii "F32MIN"
    ldn r1, r14
    addi r14, 8
    ldn r0, r14
    fmin.s r0, r1
    str r14, r0
    ret.l

; === F32MAX ( r1 r2 -- r3 ) ===
d_f32max:
    .dq d_f32min
    .db 6
    .ascii "F32MAX"
    ldn r1, r14
    addi r14, 8
    ldn r0, r14
    fmax.s r0, r1
    str r14, r0
    ret.l

; === F32= ( r1 r2 -- flag ) ===
d_f32eq:
    .dq d_f32max
    .db 4
    .ascii "F32="
    ldn r1, r14
    addi r14, 8
    ldn r0, r14
    feq.s r0, r1
    str r14, r0
    ret.l

; === F32< ( r1 r2 -- flag ) ===
d_f32lt:
    .dq d_f32eq
    .db 4
    .ascii "F32<"
    ldn r1, r14
    addi r14, 8
    ldn r0, r14
    flt.s r0, r1
    str r14, r0
    ret.l

; === F32<= ( r1 r2 -- flag ) ===
d_f32_le:
    .dq d_f32lt
    .db 5
    .ascii "F32<="
    ldn r1, r14
    addi r14, 8
    ldn r0, r14
    fle.s r0, r1
    str r14, r0
    ret.l

; === F32CLASS ( r -- r ) ===
d_f32class:
    .dq d_f32_le
    .db 8
    .ascii "F32CLASS"
    ldn r0, r14
    fclass.s r0, r0
    str r14, r0
    ret.l

; === F32ROUND ( r -- r ) ===
d_f32round:
    .dq d_f32class
    .db 8
    .ascii "F32ROUND"
    ldn r0, r14
    frnd.s.rne r0, r0
    str r14, r0
    ret.l

; === F32TRUNC ( r -- r ) ===
d_f32trunc:
    .dq d_f32round
    .db 8
    .ascii "F32TRUNC"
    ldn r0, r14
    frnd.s.rtz r0, r0
    str r14, r0
    ret.l

; === F32FLOOR ( r -- r ) ===
d_f32floor:
    .dq d_f32trunc
    .db 8
    .ascii "F32FLOOR"
    ldn r0, r14
    frnd.s.rdn r0, r0
    str r14, r0
    ret.l

; === F32CEIL ( r -- r ) ===
d_f32ceil:
    .dq d_f32floor
    .db 7
    .ascii "F32CEIL"
    ldn r0, r14
    frnd.s.rup r0, r0
    str r14, r0
    ret.l

; === S>F32 ( r -- r ) ===
d_s_to_f32:
    .dq d_f32ceil
    .db 5
    .ascii "S>F32"
    ldn r0, r14
    fcvt.s.l r0, r0
    str r14, r0
    ret.l

; === U>F32 ( r -- r ) ===
d_u_to_f32:
    .dq d_s_to_f32
    .db 5
    .ascii "U>F32"
    ldn r0, r14
    fcvt.s.lu r0, r0
    str r14, r0
    ret.l

; === F32>S ( r -- r ) ===
d_f32_to_s:
    .dq d_u_to_f32
    .db 5
    .ascii "F32>S"
    ldn r0, r14
    fcvt.l.s.rtz r0, r0
    str r14, r0
    ret.l

; === F32>U ( r -- r ) ===
d_f32_to_u:
    .dq d_f32_to_s
    .db 5
    .ascii "F32>U"
    ldn r0, r14
    fcvt.lu.s.rtz r0, r0
    str r14, r0
    ret.l

; === F64+ ( r1 r2 -- r3 ) ===
d_f64plus:
    .dq d_f32_to_u
    .db 4
    .ascii "F64+"
    ldn r1, r14
    addi r14, 8
    ldn r0, r14
    fadd.d r0, r1
    str r14, r0
    ret.l

; === F64- ( r1 r2 -- r3 ) ===
d_f64minus:
    .dq d_f64plus
    .db 4
    .ascii "F64-"
    ldn r1, r14
    addi r14, 8
    ldn r0, r14
    fsub.d r0, r1
    str r14, r0
    ret.l

; === F64* ( r1 r2 -- r3 ) ===
d_f64star:
    .dq d_f64minus
    .db 4
    .ascii "F64*"
    ldn r1, r14
    addi r14, 8
    ldn r0, r14
    fmul.d r0, r1
    str r14, r0
    ret.l

; === F64/ ( r1 r2 -- r3 ) ===
d_f64slash:
    .dq d_f64star
    .db 4
    .ascii "F64/"
    ldn r1, r14
    addi r14, 8
    ldn r0, r14
    fdiv.d r0, r1
    str r14, r0
    ret.l

; === F64SQRT ( r -- r ) ===
d_f64sqrt:
    .dq d_f64slash
    .db 7
    .ascii "F64SQRT"
    ldn r0, r14
    fsqrt.d r0, r0
    str r14, r0
    ret.l

; === F64FMA ( a b c -- a*b+c ) ===
d_f64fma:
    .dq d_f64sqrt
    .db 6
    .ascii "F64FMA"
    ldn r0, r14
    addi r14, 8
    ldn r7, r14
    addi r14, 8
    ldn r1, r14
    fma.d r0, r1, r7
    str r14, r0
    ret.l

; === F64MIN ( r1 r2 -- r3 ) ===
d_f64min:
    .dq d_f64fma
    .db 6
    .ascii "F64MIN"
    ldn r1, r14
    addi r14, 8
    ldn r0, r14
    fmin.d r0, r1
    str r14, r0
    ret.l

; === F64MAX ( r1 r2 -- r3 ) ===
d_f64max:
    .dq d_f64min
    .db 6
    .ascii "F64MAX"
    ldn r1, r14
    addi r14, 8
    ldn r0, r14
    fmax.d r0, r1
    str r14, r0
    ret.l

; === F64= ( r1 r2 -- flag ) ===
d_f64eq:
    .dq d_f64max
    .db 4
    .ascii "F64="
    ldn r1, r14
    addi r14, 8
    ldn r0, r14
    feq.d r0, r1
    str r14, r0
    ret.l

; === F64< ( r1 r2 -- flag ) ===
d_f64lt:
    .dq d_f64eq
    .db 4
    .ascii "F64<"
    ldn r1, r14
    addi r14, 8
    ldn r0, r14
    flt.d r0, r1
    str r14, r0
    ret.l

; === F64<= ( r1 r2 -- flag ) ===
d_f64_le:
    .dq d_f64lt
    .db 5
    .ascii "F64<="
    ldn r1, r14
    addi r14, 8
    ldn r0, r14
    fle.d r0, r1
    str r14, r0
    ret.l

; === F64CLASS ( r -- r ) ===
d_f64class:
    .dq d_f64_le
    .db 8
    .ascii "F64CLASS"
    ldn r0, r14
    fclass.d r0, r0
    str r14, r0
    ret.l

; === F64ROUND ( r -- r ) ===
d_f64round:
    .dq d_f64class
    .db 8
    .ascii "F64ROUND"
    ldn r0, r14
    frnd.d.rne r0, r0
    str r14, r0
    ret.l

; === F64TRUNC ( r -- r ) ===
d_f64trunc:
    .dq d_f64round
    .db 8
    .ascii "F64TRUNC"
    ldn r0, r14
    frnd.d.rtz r0, r0
    str r14, r0
    ret.l

; === F64FLOOR ( r -- r ) ===
d_f64floor:
    .dq d_f64trunc
    .db 8
    .ascii "F64FLOOR"
    ldn r0, r14
    frnd.d.rdn r0, r0
    str r14, r0
    ret.l

; === F64CEIL ( r -- r ) ===
d_f64ceil:
    .dq d_f64floor
    .db 7
    .ascii "F64CEIL"
    ldn r0, r14
    frnd.d.rup r0, r0
    str r14, r0
    ret.l

; === S>F64 ( r -- r ) ===
d_s_to_f64:
    .dq d_f64ceil
    .db 5
    .ascii "S>F64"
    ldn r0, r14
    fcvt.d.l r0, r0
    str r14, r0
    ret.l

; === U>F64 ( r -- r ) ===
d_u_to_f64:
    .dq d_s_to_f64
    .db 5
    .ascii "U>F64"
    ldn r0, r14
    fcvt.d.lu r0, r0
    str r14, r0
    ret.l

; === F64>S ( r -- r ) ===
d_f64_to_s:
    .dq d_u_to_f64
    .db 5
    .ascii "F64>S"
    ldn r0, r14
    fcvt.l.d.rtz r0, r0
    str r14, r0
    ret.l

; === F64>U ( r -- r ) ===
d_f64_to_u:
    .dq d_f64_to_s
    .db 5
    .ascii "F64>U"
    ldn r0, r14
    fcvt.lu.d.rtz r0, r0
    str r14, r0
    ret.l

; === F32>F64 ( r -- r ) ===
d_f32_to_f64:
    .dq d_f64_to_u
    .db 7
    .ascii "F32>F64"
    ldn r0, r14
    fcvt.d.s r0, r0
    str r14, r0
    ret.l

; === F64>F32 ( r -- r ) ===
d_f64_to_f32:
    .dq d_f32_to_f64
    .db 7
    .ascii "F64>F32"
    ldn r0, r14
    fcvt.s.d r0, r0
    str r14, r0
    ret.l

; === F16>F32 ( r -- r ) ===
d_f16_to_f32:
    .dq d_f64_to_f32
    .db 7
    .ascii "F16>F32"
    ldn r0, r14
    fcvt.s.h r0, r0
    str r14, r0
    ret.l

; === F32>F16 ( r -- r ) ===
d_f32_to_f16:
    .dq d_f16_to_f32
    .db 7
    .ascii "F32>F16"
    ldn r0, r14
    fcvt.h.s r0, r0
    str r14, r0
    ret.l

; === BF16>F32 ( r -- r ) ===
d_bf16_to_f32:
    .dq d_f32_to_f16
    .db 8
    .ascii "BF16>F32"
    ldn r0, r14
    fcvt.s.b r0, r0
    str r14, r0
    ret.l

; === F32>BF16 ( r -- r ) ===
d_f32_to_bf16:
    .dq d_bf16_to_f32
    .db 8
    .ascii "F32>BF16"
    ldn r0, r14
    fcvt.b.s r0, r0
    str r14, r0
    ret.l

; === F16>F64 ( r -- r ) ===
d_f16_to_f64:
    .dq d_f32_to_bf16
    .db 7
    .ascii "F16>F64"
    ldn r0, r14
    fcvt.d.h r0, r0
    str r14, r0
    ret.l

; === F64>F16 ( r -- r ) ===
d_f64_to_f16:
    .dq d_f16_to_f64
    .db 7
    .ascii "F64>F16"
    ldn r0, r14
    fcvt.h.d r0, r0
    str r14, r0
    ret.l

; === BF16>F64 ( r -- r ) ===
d_bf16_to_f64:
    .dq d_f64_to_f16
    .db 8
    .ascii "BF16>F64"
    ldn r0, r14
    fcvt.d.b r0, r0
    str r14, r0
    ret.l

; === F64>BF16 ( r -- r ) ===
d_f64_to_bf16:
    .dq d_bf16_to_f64
    .db 8
    .ascii "F64>BF16"
    ldn r0, r14
    fcvt.b.d r0, r0
    str r14, r0
    ret.l

; === ICACHE-ON ( -- ) ===
d_icache_on:
    .dq d_f64_to_bf16
    .db 9
    .ascii "ICACHE-ON"
    ldi64 r11, w_icache_on
    call.l r11
    ret.l

; === ICACHE-OFF ( -- ) ===
d_icache_off:
    .dq d_icache_on
    .db 10
    .ascii "ICACHE-OFF"
    ldi64 r11, w_icache_off
    call.l r11
    ret.l

; === ICACHE-INV ( -- ) ===
d_icache_inv:
    .dq d_icache_off
    .db 10
    .ascii "ICACHE-INV"
    ldi64 r11, w_icache_inv
    call.l r11
    ret.l

; === ICACHE-HITS ( -- n ) ===
d_icache_hits:
    .dq d_icache_inv
    .db 11
    .ascii "ICACHE-HITS"
    ldi64 r11, w_icache_hits
    call.l r11
    ret.l

; === ICACHE-MISSES ( -- n ) ===
d_icache_misses:
    .dq d_icache_hits
    .db 13
    .ascii "ICACHE-MISSES"
    ldi64 r11, w_icache_misses
    call.l r11
    ret.l

; === CLUSTER-EN! ( mask -- ) ===
d_cluster_en_store:
    .dq d_icache_misses
    .db 11
    .ascii "CLUSTER-EN!"
    ldi64 r11, w_cluster_en_store
    call.l r11
    ret.l

; === CLUSTER-EN@ ( -- mask ) ===
d_cluster_en_fetch:
    .dq d_cluster_en_store
    .db 11
    .ascii "CLUSTER-EN@"
    ldi64 r11, w_cluster_en_fetch
    call.l r11
    ret.l

; === BARRIER-ARRIVE ( -- ) ===
d_barrier_arrive:
    .dq d_cluster_en_fetch
    .db 14
    .ascii "BARRIER-ARRIVE"
    ldi64 r11, w_barrier_arrive
    call.l r11
    ret.l

; === BARRIER-STATUS ( -- n ) ===
d_barrier_status:
    .dq d_barrier_arrive
    .db 14
    .ascii "BARRIER-STATUS"
    ldi64 r11, w_barrier_status
    call.l r11
    ret.l

; === SPAD ( -- addr ) ===
d_spad:
    .dq d_barrier_status
    .db 4
    .ascii "SPAD"
    ldi64 r11, w_spad
    call.l r11
    ret.l

; === HBW-BASE ( -- addr ) ===
d_hbw_base:
    .dq d_spad
    .db 8
    .ascii "HBW-BASE"
    ldi64 r11, w_hbw_base
    call.l r11
    ret.l

; === HBW-SIZE ( -- u ) ===
d_hbw_size:
    .dq d_hbw_base
    .db 8
    .ascii "HBW-SIZE"
    ldi64 r11, w_hbw_size
    call.l r11
    ret.l

; === EXT-MEM-BASE ( -- addr ) ===
d_ext_mem_base:
    .dq d_hbw_size
    .db 12
    .ascii "EXT-MEM-BASE"
    ldi64 r11, w_ext_mem_base
    call.l r11
    ret.l

; === EXT-MEM-SIZE ( -- u ) ===
d_ext_mem_size:
    .dq d_ext_mem_base
    .db 12
    .ascii "EXT-MEM-SIZE"
    ldi64 r11, w_ext_mem_size
    call.l r11
    ret.l

; === VRAM-BASE ( -- addr ) ===
d_vram_base:
    .dq d_ext_mem_size
    .db 9
    .ascii "VRAM-BASE"
    ldi64 r11, w_vram_base
    call.l r11
    ret.l

; === VRAM-SIZE ( -- u ) ===
d_vram_size:
    .dq d_vram_base
    .db 9
    .ascii "VRAM-SIZE"
    ldi64 r11, w_vram_size
    call.l r11
    ret.l

; === N-FULL ( -- n ) ===
d_n_full:
    .dq d_vram_size
    .db 6
    .ascii "N-FULL"
    ldi64 r11, w_n_full
    call.l r11
    ret.l

; === MICRO? ( id -- flag ) ===
d_micro_q:
    .dq d_n_full
    .db 6
    .ascii "MICRO?"
    ldi64 r11, w_micro_q
    call.l r11
    ret.l

; === SP@ ( -- addr ) ===
d_sp_fetch:
    .dq d_micro_q
    .db 3
    .ascii "SP@"
    ldi64 r11, w_sp_fetch
    call.l r11
    ret.l

; === SP! ( addr -- ) [IMMEDIATE] ===
d_sp_store:
    .dq d_sp_fetch
    .db 0x83
    .ascii "SP!"
    ldi64 r11, w_sp_store
    call.l r11
    ret.l

; === RP@ ( -- addr ) ===
d_rp_fetch:
    .dq d_sp_store
    .db 3
    .ascii "RP@"
    ldi64 r11, w_rp_fetch
    call.l r11
    ret.l

; === RP! ( addr -- ) [IMMEDIATE] ===
d_rp_store:
    .dq d_rp_fetch
    .db 0x83
    .ascii "RP!"
    ldi64 r11, w_rp_store
    call.l r11
    ret.l

; === ENTER-USER ( -- ) ===
d_enter_user:
    .dq d_rp_store
    .db 10
    .ascii "ENTER-USER"
    ldi64 r11, w_enter_user
    call.l r11
    ret.l

; === SYS-EXIT ( -- ) ===
d_sys_exit:
    .dq d_enter_user
    .db 8
    .ascii "SYS-EXIT"
    ldi64 r11, w_sys_exit
    call.l r11
    ret.l

; === PRIV@ ( -- n ) ===
d_priv_fetch:
    .dq d_sys_exit
    .db 5
    .ascii "PRIV@"
    ldi64 r11, w_priv_fetch
    call.l r11
    ret.l

; === MPU-BASE! ( n -- ) ===
d_mpu_base_store:
    .dq d_priv_fetch
    .db 9
    .ascii "MPU-BASE!"
    ldi64 r11, w_mpu_base_store
    call.l r11
    ret.l

; === MPU-LIMIT! ( n -- ) ===
d_mpu_limit_store:
    .dq d_mpu_base_store
    .db 10
    .ascii "MPU-LIMIT!"
    ldi64 r11, w_mpu_limit_store
    call.l r11
    ret.l

; === MPU-BASE@ ( -- n ) ===
d_mpu_base_fetch:
    .dq d_mpu_limit_store
    .db 9
    .ascii "MPU-BASE@"
    ldi64 r11, w_mpu_base_fetch
    call.l r11
    ret.l

; === MPU-LIMIT@ ( -- n ) ===
d_mpu_limit_fetch:
    .dq d_mpu_base_fetch
    .db 10
    .ascii "MPU-LIMIT@"
    ldi64 r11, w_mpu_limit_fetch
    call.l r11
    ret.l

; === CL-PRIV! ( n -- ) ===
d_cl_priv_store:
    .dq d_mpu_limit_fetch
    .db 8
    .ascii "CL-PRIV!"
    ldi64 r11, w_cl_priv_store
    call.l r11
    ret.l

; === CL-PRIV@ ( -- n ) ===
d_cl_priv_fetch:
    .dq d_cl_priv_store
    .db 8
    .ascii "CL-PRIV@"
    ldi64 r11, w_cl_priv_fetch
    call.l r11
    ret.l

; === CL-MPU-BASE! ( n -- ) ===
d_cl_mpu_base_store:
    .dq d_cl_priv_fetch
    .db 12
    .ascii "CL-MPU-BASE!"
    ldi64 r11, w_cl_mpu_base_store
    call.l r11
    ret.l

; === CL-MPU-LIMIT! ( n -- ) ===
d_cl_mpu_limit_store:
    .dq d_cl_mpu_base_store
    .db 13
    .ascii "CL-MPU-LIMIT!"
    ldi64 r11, w_cl_mpu_limit_store
    call.l r11
    ret.l

; === CL-MPU-BASE@ ( -- n ) ===
d_cl_mpu_base_fetch:
    .dq d_cl_mpu_limit_store
    .db 12
    .ascii "CL-MPU-BASE@"
    ldi64 r11, w_cl_mpu_base_fetch
    call.l r11
    ret.l

; === CL-MPU-LIMIT@ ( -- n ) ===
d_cl_mpu_limit_fetch:
    .dq d_cl_mpu_base_fetch
    .db 13
    .ascii "CL-MPU-LIMIT@"
    ldi64 r11, w_cl_mpu_limit_fetch
    call.l r11
    ret.l

; === SEP-PSEL@ ( -- n ) ===  [Phase 9]
d_sep_psel_fetch:
    .dq d_cl_mpu_limit_fetch
    .db 9
    .ascii "SEP-PSEL@"
    ldi64 r11, w_sep_psel_fetch
    call.l r11
    ret.l

; === SEP-XSEL@ ( -- n ) ===  [Phase 9]
d_sep_xsel_fetch:
    .dq d_sep_psel_fetch
    .db 9
    .ascii "SEP-XSEL@"
    ldi64 r11, w_sep_xsel_fetch
    call.l r11
    ret.l

; === SEP-T@ ( -- n ) ===  [Phase 9]
d_sep_t_fetch:
    .dq d_sep_xsel_fetch
    .db 6
    .ascii "SEP-T@"
    ldi64 r11, w_sep_t_fetch
    call.l r11
    ret.l

; === SEP-SNAP ( -- ) ===  [Phase 9]
d_sep_snap:
    .dq d_sep_t_fetch
    .db 8
    .ascii "SEP-SNAP"
    ldi64 r11, w_sep_snap
    call.l r11
    ret.l

; === FB-BASE! ( addr -- ) ===
d_fb_base_store:
    .dq d_sep_snap
    .db 8
    .ascii "FB-BASE!"
    ldi64 r11, w_fb_base_store
    call.l r11
    ret.l

; === FB-WIDTH! ( n -- ) ===
d_fb_width_store:
    .dq d_fb_base_store
    .db 9
    .ascii "FB-WIDTH!"
    ldi64 r11, w_fb_width_store
    call.l r11
    ret.l

; === FB-HEIGHT! ( n -- ) ===
d_fb_height_store:
    .dq d_fb_width_store
    .db 10
    .ascii "FB-HEIGHT!"
    ldi64 r11, w_fb_height_store
    call.l r11
    ret.l

; === FB-STRIDE! ( n -- ) ===
d_fb_stride_store:
    .dq d_fb_height_store
    .db 10
    .ascii "FB-STRIDE!"
    ldi64 r11, w_fb_stride_store
    call.l r11
    ret.l

; === FB-MODE! ( n -- ) ===
d_fb_mode_store:
    .dq d_fb_stride_store
    .db 8
    .ascii "FB-MODE!"
    ldi64 r11, w_fb_mode_store
    call.l r11
    ret.l

; === FB-MODE@ ( -- n ) ===
d_fb_mode_fetch:
    .dq d_fb_mode_store
    .db 8
    .ascii "FB-MODE@"
    ldi64 r11, w_fb_mode_fetch
    call.l r11
    ret.l

; === FB-ENABLE ( -- ) ===
d_fb_enable:
    .dq d_fb_mode_fetch
    .db 9
    .ascii "FB-ENABLE"
    ldi64 r11, w_fb_enable
    call.l r11
    ret.l

; === FB-DISABLE ( -- ) ===
d_fb_disable:
    .dq d_fb_enable
    .db 10
    .ascii "FB-DISABLE"
    ldi64 r11, w_fb_disable
    call.l r11
    ret.l

; === FB-VSYNC@ ( -- n ) ===
d_fb_vsync_fetch:
    .dq d_fb_disable
    .db 9
    .ascii "FB-VSYNC@"
    ldi64 r11, w_fb_vsync_fetch
    call.l r11
    ret.l

; === FB-VSYNC-ACK ( -- ) ===
d_fb_vsync_ack:
    .dq d_fb_vsync_fetch
    .db 12
    .ascii "FB-VSYNC-ACK"
    ldi64 r11, w_fb_vsync_ack
    call.l r11
    ret.l

; === FB-PAL! ( rgb index -- ) ===
d_fb_pal_store:
    .dq d_fb_vsync_ack
    .db 7
    .ascii "FB-PAL!"
    ldi64 r11, w_fb_pal_store
    call.l r11
    ret.l

; === FB-STATUS@ ( -- n ) ===
d_fb_status_fetch:
    .dq d_fb_pal_store
    .db 10
    .ascii "FB-STATUS@"
    ldi64 r11, w_fb_status_fetch
    call.l r11
    ret.l

; === FB-SETUP ( width height mode -- ) ===
d_fb_setup:
    .dq d_fb_status_fetch
    .db 8
    .ascii "FB-SETUP"
    ldi64 r11, w_fb_setup
    call.l r11
    ret.l

; === [DEFINED] (IMMEDIATE) ===
d_defined:
    .dq d_fb_setup
    .db 0x89                  ; IMMEDIATE | len 9
    .ascii "[DEFINED]"
    ldi64 r11, w_defined
    call.l r11
    ret.l

; === [UNDEFINED] (IMMEDIATE) ===
d_undefined:
    .dq d_defined
    .db 0x8B                  ; IMMEDIATE | len 11
    .ascii "[UNDEFINED]"
    ldi64 r11, w_undefined
    call.l r11
    ret.l

; === [IF] (IMMEDIATE) ===
d_cond_if:
    .dq d_undefined
    .db 0x84                  ; IMMEDIATE | len 4
    .ascii "[IF]"
    ldi64 r11, w_cond_if
    call.l r11
    ret.l

; === [ELSE] (IMMEDIATE) ===
d_cond_else:
    .dq d_cond_if
    .db 0x86                  ; IMMEDIATE | len 6
    .ascii "[ELSE]"
    ldi64 r11, w_cond_else
    call.l r11
    ret.l

; === [THEN] (IMMEDIATE) ===
d_cond_then:
    .dq d_cond_else
    .db 0x86                  ; IMMEDIATE | len 6
    .ascii "[THEN]"
    ldi64 r11, w_cond_then
    call.l r11
    ret.l

; === JIT-ON ===
d_jit_on:
    .dq d_cond_then
    .db 6
    .ascii "JIT-ON"
    ldi64 r11, w_jit_on
    call.l r11
    ret.l

; === JIT-OFF ===
d_jit_off:
    .dq d_jit_on
    .db 7
    .ascii "JIT-OFF"
    ldi64 r11, w_jit_off
    call.l r11
    ret.l

; === JIT-STATS ===
d_jit_stats:
    .dq d_jit_off
    .db 9
    .ascii "JIT-STATS"
    ldi64 r11, w_jit_stats
    call.l r11
    ret.l

; === JIT-RESET ===
d_jit_reset:
    .dq d_jit_stats
    .db 9
    .ascii "JIT-RESET"
    ldi64 r11, w_jit_reset
    call.l r11
    ret.l

; === _RELOC-ACTIVE ===
d_reloc_active:
    .dq d_jit_reset
    .db 13
    .ascii "_RELOC-ACTIVE"
    ldi64 r1, var_reloc_active
    subi r14, 8
    str r14, r1
    ret.l

; === _RELOC-COUNT ===
d_reloc_count:
    .dq d_reloc_active
    .db 12
    .ascii "_RELOC-COUNT"
    ldi64 r1, var_reloc_count
    subi r14, 8
    str r14, r1
    ret.l

; === _RELOC-BUF ===
d_reloc_buf:
    .dq d_reloc_count
    .db 10
    .ascii "_RELOC-BUF"
    ldi64 r1, var_reloc_buf
    subi r14, 8
    str r14, r1
    ret.l

; === PAUSE ===
d_pause:
    .dq d_reloc_buf
    .db 5
    .ascii "PAUSE"
    ldi64 r11, w_pause
    call.l r11
    ret.l

; === TASK-YIELD ===
d_task_yield:
    .dq d_pause
    .db 10
    .ascii "TASK-YIELD"
    ldi64 r11, w_task_yield
    call.l r11
    ret.l

; === BACKGROUND ===
d_background:
    .dq d_task_yield
    .db 10
    .ascii "BACKGROUND"
    ldi64 r11, w_background
    call.l r11
    ret.l

; === TASK-STOP ===
d_task_stop:
    .dq d_background
    .db 9
    .ascii "TASK-STOP"
    ldi64 r11, w_task_stop
    call.l r11
    ret.l

; === TASK? ===
d_task_status:
    .dq d_task_stop
    .db 5
    .ascii "TASK?"
    ldi64 r11, w_task_status
    call.l r11
    ret.l

; === BACKGROUND2 ===
d_background2:
    .dq d_task_status
    .db 11
    .ascii "BACKGROUND2"
    ldi64 r11, w_background2
    call.l r11
    ret.l

; === BACKGROUND3 ===
d_background3:
    .dq d_background2
    .db 11
    .ascii "BACKGROUND3"
    ldi64 r11, w_background3
    call.l r11
    ret.l

; === #TASKS ===
d_task_count:
    .dq d_background3
    .db 6
    .ascii "#TASKS"
    ldi64 r11, w_task_count
    call.l r11
    ret.l

; === TASK-ID ===
d_task_id:
    .dq d_task_count
    .db 7
    .ascii "TASK-ID"
    ldi64 r11, w_task_id
    call.l r11
    ret.l

; === COLS ===
d_cols:
    .dq d_task_id
    .db 4
    .ascii "COLS"
    ldi64 r11, w_cols
    call.l r11
    ret.l

; === ROWS ===
d_rows:
    .dq d_cols
    .db 4
    .ascii "ROWS"
    ldi64 r11, w_rows
    call.l r11
    ret.l

; === TERMSIZE ===
d_termsize:
    .dq d_rows
    .db 8
    .ascii "TERMSIZE"
    ldi64 r11, w_termsize
    call.l r11
    ret.l

; === RESIZED? ===
d_resized_q:
    .dq d_termsize
    .db 8
    .ascii "RESIZED?"
    ldi64 r11, w_resized_q
    call.l r11
    ret.l

; === RESIZE-DENIED? ===
d_resize_denied_q:
    .dq d_resized_q
    .db 14
    .ascii "RESIZE-DENIED?"
    ldi64 r11, w_resize_denied_q
    call.l r11
    ret.l

; === RESIZE-REQUEST ===
d_resize_request:
    .dq d_resize_denied_q
    .db 14
    .ascii "RESIZE-REQUEST"
    ldi64 r11, w_resize_request
    call.l r11
    ret.l

; === :NONAME ===
d_colonnoname:
    .dq d_resize_request
    .db 7
    .ascii ":NONAME"
    ldi64 r11, w_colonnoname
    call.l r11
    ret.l

; === [: ===
d_quote_open:
    .dq d_colonnoname
    .db 0x82
    .ascii "[:"
    ldi64 r11, w_quote_open
    call.l r11
    ret.l

; === ;] ===
d_quote_close:
    .dq d_quote_open
    .db 0x82
    .ascii ";]"
    ldi64 r11, w_quote_close
    call.l r11
    ret.l

; === CRC-FEED-BYTE ===
d_crc_feed_byte:
    .dq d_quote_close
    .db 13
    .ascii "CRC-FEED-BYTE"
    ldi64 r11, w_crc_feed_byte
    call.l r11
    ret.l

; === CRC-RAW-FINAL@ ===
d_crc_raw_final_fetch:
    .dq d_crc_feed_byte
    .db 14
    .ascii "CRC-RAW-FINAL@"
    ldi64 r11, w_crc_raw_final_fetch
    call.l r11
    ret.l

; === CRC-FINAL@ ===
d_crc_final_fetch:
    .dq d_crc_raw_final_fetch
    .db 10
    .ascii "CRC-FINAL@"
    ldi64 r11, w_crc_final_fetch
    call.l r11
    ret.l

; === CRYPTO-CAPS@ ===
d_crypto_caps_fetch:
    .dq d_crc_final_fetch
    .db 12
    .ascii "CRYPTO-CAPS@"
    ldi64 r11, w_crypto_caps_fetch
    call.l r11
    ret.l

; === TX-FLUSH ===
d_tx_flush:
    .dq d_crypto_caps_fetch
    .db 8
    .ascii "TX-FLUSH"
    ldi64 r11, tx_flush
    call.l r11
    ret.l

; SHA-512 ABI extensions are append-only so every older built-in dictionary
; ordinal remains stable.
; === SHA512-INIT ===
d_sha512_init:
    .dq d_tx_flush
    .db 11
    .ascii "SHA512-INIT"
    ldi64 r11, w_sha512_init
    call.l r11
    ret.l

; === SHA512-UPDATE ===
d_sha512_update:
    .dq d_sha512_init
    .db 13
    .ascii "SHA512-UPDATE"
    ldi64 r11, w_sha512_update
    call.l r11
    ret.l

; === SHA512-FINAL ===
d_sha512_final:
    .dq d_sha512_update
    .db 12
    .ascii "SHA512-FINAL"
    ldi64 r11, w_sha512_final
    call.l r11
    ret.l

; === SHA512-CLEAR ===
d_sha512_clear:
    .dq d_sha512_final
    .db 12
    .ascii "SHA512-CLEAR"
    ldi64 r11, w_sha512_clear
    call.l r11
    ret.l

; Shared SHA-2 span qualification is append-only so every older built-in
; dictionary ordinal remains stable.
; === SHA2-SPAN-STATUS ===
d_sha2_span_status:
    .dq d_sha512_clear
    .db 16
    .ascii "SHA2-SPAN-STATUS"
    ldi64 r11, w_sha2_span_status
    call.l r11
    ret.l

; Checked entropy publication is append-only so every older built-in
; dictionary ordinal remains stable.
; === ENTROPY-FILL ===
d_entropy_fill:
    .dq d_sha2_span_status
    .db 12
    .ascii "ENTROPY-FILL"
    ldi64 r11, w_entropy_fill
    call.l r11
    ret.l

; Checked entropy readiness is append-only and follows the bulk boundary.
; === ENTROPY-READY? ===
d_entropy_ready:
    .dq d_entropy_fill
    .db 14
    .ascii "ENTROPY-READY?"
    ldi64 r11, w_entropy_ready
    call.l r11
    ret.l

; Protocol-neutral caller span qualification remains append-only.
; === CALLER-SPAN-STATUS ===
d_caller_span_status:
    .dq d_entropy_ready
    .db 18
    .ascii "CALLER-SPAN-STATUS"
    ldi64 r11, w_caller_span_status
    call.l r11
    ret.l

; Full-TACC guest ABI words are append-only so every older built-in dictionary
; ordinal remains stable.
; === TAMAC ===
d_tamac:
    .dq d_caller_span_status
    .db 5
    .ascii "TAMAC"
    ldi64 r11, w_tamac
    call.l r11
    ret.l

; === TACC-TRY ===
d_tacc_try:
    .dq d_tamac
    .db 8
    .ascii "TACC-TRY"
    ldi64 r11, w_tacc_try
    call.l r11
    ret.l

; === TACC-CLEAR ===
d_tacc_clear:
    .dq d_tacc_try
    .db 10
    .ascii "TACC-CLEAR"
    ldi64 r11, w_tacc_clear
    call.l r11
    ret.l

; === TACC-LOAD ===
d_tacc_load:
    .dq d_tacc_clear
    .db 9
    .ascii "TACC-LOAD"
    ldi64 r11, w_tacc_load
    call.l r11
    ret.l

; === TACC-STORE ===
d_tacc_store:
    .dq d_tacc_load
    .db 10
    .ascii "TACC-STORE"
    ldi64 r11, w_tacc_store
    call.l r11
    ret.l

; === TACC-RELEASE ===
d_tacc_release:
    .dq d_tacc_store
    .db 12
    .ascii "TACC-RELEASE"
    ldi64 r11, w_tacc_release
    call.l r11
    ret.l

; === TACC-STATUS@ ===
d_tacc_status_fetch:
    .dq d_tacc_release
    .db 12
    .ascii "TACC-STATUS@"
    ldi64 r11, w_tacc_status_fetch
    call.l r11
    ret.l

; === TACC-CLAIM? ===
d_tacc_claim_q:
    .dq d_tacc_status_fetch
    .db 11
    .ascii "TACC-CLAIM?"
    ldi64 r11, w_tacc_claim_q
    call.l r11
    ret.l

; === DICT-BOUNDS! ===
d_dict_bounds_store:
    .dq d_tacc_claim_q
    .db 12
    .ascii "DICT-BOUNDS!"
    ldi64 r11, w_dict_bounds_store
    call.l r11
    ret.l

; === DICT-BOUNDS-OFF ===
d_dict_bounds_off:
    .dq d_dict_bounds_store
    .db 15
    .ascii "DICT-BOUNDS-OFF"
    ldi64 r11, w_dict_bounds_off
    call.l r11
    ret.l

; === DICT-BASE@ ===
d_dict_base_fetch:
    .dq d_dict_bounds_off
    .db 10
    .ascii "DICT-BASE@"
    ldi64 r11, w_dict_base_fetch
    call.l r11
    ret.l

; === DICT-LIMIT@ ===
d_dict_limit_fetch:
    .dq d_dict_base_fetch
    .db 11
    .ascii "DICT-LIMIT@"
    ldi64 r11, w_dict_limit_fetch
    call.l r11
    ret.l

; === DICT-FAULT-XT! ===
d_dict_fault_xt_store:
    .dq d_dict_limit_fetch
    .db 14
    .ascii "DICT-FAULT-XT!"
    ldi64 r11, w_dict_fault_xt_store
    call.l r11
    ret.l

; === FAULT-XT! ===
d_fault_xt_store:
    .dq d_dict_fault_xt_store
    .db 9
    .ascii "FAULT-XT!"
    ldi64 r11, w_fault_xt_store
    call.l r11
    ret.l

; === IDLE-UNTIL ===
d_idle_until:
    .dq d_fault_xt_store
    .db 10
    .ascii "IDLE-UNTIL"
    ldi64 r11, w_idle_until
    call.l r11
    ret.l

; === IDLE-MS ===
d_idle_ms:
    .dq d_idle_until
    .db 7
    .ascii "IDLE-MS"
    ldi64 r11, w_idle_ms
    call.l r11
    ret.l

; === DICT-INDEX! ===
d_dict_index_store:
    .dq d_idle_ms
    .db 11
    .ascii "DICT-INDEX!"
    ldi64 r11, w_dict_index_store
    call.l r11
    ret.l

; === DICT-INDEX@ ===
d_dict_index_fetch:
    .dq d_dict_index_store
    .db 11
    .ascii "DICT-INDEX@"
    ldi64 r11, w_dict_index_fetch
    call.l r11
    ret.l

; === DICT-INDEX-NOTIFY! ===
d_dict_index_notify_store:
    .dq d_dict_index_fetch
    .db 18
    .ascii "DICT-INDEX-NOTIFY!"
    ldi64 r11, w_dict_index_notify_store
    call.l r11
    ret.l

; === DICT-ROLLBACK ===
d_dict_rollback:
    .dq d_dict_index_notify_store
    .db 13
    .ascii "DICT-ROLLBACK"
    ldi64 r11, w_dict_rollback
    call.l r11
    ret.l

; === LATEST! ===
d_latest_store:
    .dq d_dict_rollback
    .db 7
    .ascii "LATEST!"
    ldi64 r11, w_latest_store
    call.l r11
    ret.l

; === WOTS-CHAIN ===
d_wots_chain:
    .dq d_latest_store
    .db 10
    .ascii "WOTS-CHAIN"
    ldi64 r11, w_wots_chain
    call.l r11
    ret.l

; === AES-MODE! ===
d_aes_mode_store:
    .dq d_wots_chain
    .db 9
    .ascii "AES-MODE!"
    ldi64 r11, w_aes_mode_store
    call.l r11
    ret.l

; === AES-CBC-IV! ===
d_aes_cbc_iv_store:
    .dq d_aes_mode_store
    .db 11
    .ascii "AES-CBC-IV!"
    ldi64 r11, w_aes_cbc_iv_store
    call.l r11
    ret.l

; === SHA384-INIT ===
d_sha384_init:
    .dq d_aes_cbc_iv_store
    .db 11
    .ascii "SHA384-INIT"
    ldi64 r11, w_sha384_init
    call.l r11
    ret.l

; === SHA384-FINAL ===
d_sha384_final:
    .dq d_sha384_init
    .db 12
    .ascii "SHA384-FINAL"
    ldi64 r11, w_sha384_final
    call.l r11
    ret.l

; The storage unit words append after SHA-384.
; === DISK-UNITS ===
d_disk_units:
    .dq d_sha384_final
    .db 10
    .ascii "DISK-UNITS"
    ldi64 r11, w_disk_units
    call.l r11
    ret.l

; === UNIT-DISK@ ===
d_unit_disk_status:
    .dq d_disk_units
    .db 10
    .ascii "UNIT-DISK@"
    ldi64 r11, w_unit_disk_status
    call.l r11
    ret.l

; === UNIT-DISK-SECTORS ===
d_unit_disk_sectors:
    .dq d_unit_disk_status
    .db 17
    .ascii "UNIT-DISK-SECTORS"
    ldi64 r11, w_unit_disk_sectors
    call.l r11
    ret.l

; === UNIT-DISK-MEDIA-GEN ===
d_unit_disk_media_gen:
    .dq d_unit_disk_sectors
    .db 19
    .ascii "UNIT-DISK-MEDIA-GEN"
    ldi64 r11, w_unit_disk_media_gen
    call.l r11
    ret.l

; === UNIT-DISK-CAPS ===
d_unit_disk_caps:
    .dq d_unit_disk_media_gen
    .db 14
    .ascii "UNIT-DISK-CAPS"
    ldi64 r11, w_unit_disk_caps
    call.l r11
    ret.l

; === UNIT-DISK-READ-GEN-CHECKED ===
d_unit_disk_read_gen_checked:
    .dq d_unit_disk_caps
    .db 26
    .ascii "UNIT-DISK-READ-GEN-CHECKED"
    ldi64 r11, w_unit_disk_read_gen_checked
    call.l r11
    ret.l

; === UNIT-DISK-WRITE-GEN-CHECKED ===
d_unit_disk_write_gen_checked:
    .dq d_unit_disk_read_gen_checked
    .db 27
    .ascii "UNIT-DISK-WRITE-GEN-CHECKED"
    ldi64 r11, w_unit_disk_write_gen_checked
    call.l r11
    ret.l

; === UNIT-DISK-FLUSH-GEN-CHECKED ===
d_unit_disk_flush_gen_checked:
    .dq d_unit_disk_write_gen_checked
    .db 27
    .ascii "UNIT-DISK-FLUSH-GEN-CHECKED"
    ldi64 r11, w_unit_disk_flush_gen_checked
    call.l r11
    ret.l

; The QUIT callback appends after the storage unit words.
; === QUIT-XT! ===
d_quit_xt_store:
    .dq d_unit_disk_flush_gen_checked
    .db 8
    .ascii "QUIT-XT!"
    ldi64 r11, w_quit_xt_store
    call.l r11
    ret.l

; The string scan appends after it.
; === SCAN ===
d_scan:
    .dq d_quit_xt_store
    .db 4
    .ascii "SCAN"
    ldi64 r11, w_scan
    call.l r11
    ret.l

; The dictionary's code kind appends after it.
; === DICT-MACHINE-CODE? ===
d_dict_machine_code_q:
    .dq d_scan
    .db 18
    .ascii "DICT-MACHINE-CODE?"
    ldi64 r11, w_dict_machine_code_q
    call.l r11
    ret.l

; The token replay appends after it.
; === TOKEN-REPLAY ===
d_token_replay:
    .dq d_dict_machine_code_q
    .db 12
    .ascii "TOKEN-REPLAY"
    ldi64 r11, w_token_replay
    call.l r11
    ret.l

; The identity of what booted appends after it.
; === BOOT-ID ===
d_boot_id:
    .dq d_token_replay
    .db 7
    .ascii "BOOT-ID"
    ldi64 r11, w_boot_id
    call.l r11
    ret.l

; The words of borrowed tile work append after it: TAMAC's broadcast form,
; that form over consecutive tiles, a checked store of what TACC holds, and
; a checked move of an image through TACC.
; === TAMAC-SCALAR ===
d_tamac_scalar:
    .dq d_boot_id
    .db 12
    .ascii "TAMAC-SCALAR"
    ldi64 r11, w_tamac_scalar
    call.l r11
    ret.l

; === TAMAC-SCALARS ===
d_tamac_scalars:
    .dq d_tamac_scalar
    .db 13
    .ascii "TAMAC-SCALARS"
    ldi64 r11, w_tamac_scalars
    call.l r11
    ret.l

; === TACC-SEND ===
d_tacc_send:
    .dq d_tamac_scalars
    .db 9
    .ascii "TACC-SEND"
    ldi64 r11, w_tacc_send
    call.l r11
    ret.l

; === TACC-RELAY ===
d_tacc_relay:
    .dq d_tacc_send
    .db 10
    .ascii "TACC-RELAY"
    ldi64 r11, w_tacc_relay
    call.l r11
    ret.l

; The relocation buffer's capacity appends after it.
; === _RELOC-CAP ===
d_reloc_cap:
    .dq d_tacc_relay
    .db 10
    .ascii "_RELOC-CAP"
    ldi64 r1, var_reloc_cap
    subi r14, 8
    str r14, r1
    ret.l

; The whole pending signal mask appends after it.
; === IPI-PENDING ===
d_ipi_pending:
    .dq d_reloc_cap
    .db 11
    .ascii "IPI-PENDING"
    ldi64 r11, w_ipi_pending
    call.l r11
    ret.l

; === STACK-FLOOR! ===
d_stack_floor_store:
    .dq d_ipi_pending
    .db 12
    .ascii "STACK-FLOOR!"
    ldi64 r11, w_stack_floor_store
    call.l r11
    ret.l

; === STACK-BOUNDS@ ===
d_stack_bounds_fetch:
    .dq d_stack_floor_store
    .db 13
    .ascii "STACK-BOUNDS@"
    ldi64 r11, w_stack_bounds_fetch
    call.l r11
    ret.l

; === STACK-FAULT-BASE ===
d_stack_fault_base:
    .dq d_stack_bounds_fetch
    .db 16
    .ascii "STACK-FAULT-BASE"
    ldi64 r11, w_stack_fault_base
    call.l r11
    ret.l

; === Microcore Kernel Words (Part 3g) ===
d_kernel_colon:
    .dq d_stack_fault_base
    .db 7
    .ascii "KERNEL:"
    ldi64 r11, w_kernel_colon
    call.l r11
    ret.l

d_semi_kernel:
    .dq d_kernel_colon
    .db 0x87                            ; IMMEDIATE | len 7
    .ascii ";KERNEL"
    ldi64 r11, w_semi_kernel
    call.l r11
    ret.l

d_kernel_q:
    .dq d_semi_kernel
    .db 7
    .ascii "KERNEL?"
    ldi64 r11, w_kernel_q
    call.l r11
    ret.l

d_kernel_run:
    .dq d_kernel_q
    .db 10
    .ascii "KERNEL-RUN"
    ldi64 r11, w_kernel_run
    call.l r11
    ret.l

d_kernel_wait:
    .dq d_kernel_run
    .db 11
    .ascii "KERNEL-WAIT"
    ldi64 r11, w_kernel_wait
    call.l r11
    ret.l

d_kernel_status:
    .dq d_kernel_wait
    .db 13
    .ascii "KERNEL-STATUS"
    ldi64 r11, w_kernel_status
    call.l r11
    ret.l

d_kernel_result_fetch:
    .dq d_kernel_status
    .db 14
    .ascii "KERNEL-RESULT@"
    ldi64 r11, w_kernel_result_fetch
    call.l r11
    ret.l

d_krn_crc_init:
    .dq d_kernel_result_fetch
    .db 12
    .ascii "KRN-CRC-INIT"
    ldi64 r11, w_krn_only_trap
    call.l r11
    ret.l

d_krn_crc_seed:
    .dq d_krn_crc_init
    .db 12
    .ascii "KRN-CRC-SEED"
    ldi64 r11, w_krn_only_trap
    call.l r11
    ret.l

d_krn_crc_b:
    .dq d_krn_crc_seed
    .db 9
    .ascii "KRN-CRC-B"
    ldi64 r11, w_krn_only_trap
    call.l r11
    ret.l

d_krn_crc_q:
    .dq d_krn_crc_b
    .db 9
    .ascii "KRN-CRC-Q"
    ldi64 r11, w_krn_only_trap
    call.l r11
    ret.l

d_krn_crc_fin:
    .dq d_krn_crc_q
    .db 11
    .ascii "KRN-CRC-FIN"
    ldi64 r11, w_krn_only_trap
    call.l r11
    ret.l

d_krn_crc_finraw:
    .dq d_krn_crc_fin
    .db 14
    .ascii "KRN-CRC-FINRAW"
    ldi64 r11, w_krn_only_trap
    call.l r11
    ret.l

d_krn_sha256_init:
    .dq d_krn_crc_finraw
    .db 15
    .ascii "KRN-SHA256-INIT"
    ldi64 r11, w_krn_only_trap
    call.l r11
    ret.l

d_krn_sha256_block:
    .dq d_krn_sha256_init
    .db 16
    .ascii "KRN-SHA256-BLOCK"
    ldi64 r11, w_krn_only_trap
    call.l r11
    ret.l

d_krn_sha256_word:
    .dq d_krn_sha256_block
    .db 15
    .ascii "KRN-SHA256-WORD"
    ldi64 r11, w_krn_only_trap
    call.l r11
    ret.l

d_krn_sha256_release:
    .dq d_krn_sha256_word
    .db 18
    .ascii "KRN-SHA256-RELEASE"
    ldi64 r11, w_krn_only_trap
    call.l r11
    ret.l

; Bounded output capture and on-machine token-stream recording append
; at the frontier so every earlier dictionary entry keeps its address.
d_out_capture_start:
    .dq d_krn_sha256_release
    .db 17
    .ascii "OUT-CAPTURE-START"
    ldi64 r11, w_out_capture_start
    call.l r11
    ret.l

d_out_capture_end:
    .dq d_out_capture_start
    .db 15
    .ascii "OUT-CAPTURE-END"
    ldi64 r11, w_out_capture_end
    call.l r11
    ret.l

d_token_rec_start:
    .dq d_out_capture_end
    .db 15
    .ascii "TOKEN-REC-START"
    ldi64 r11, w_token_rec_start
    call.l r11
    ret.l

latest_entry:
d_token_rec_end:
    .dq d_token_rec_start
    .db 13
    .ascii "TOKEN-REC-END"
    ldi64 r11, w_token_rec_end
    call.l r11
    ret.l

; =====================================================================
;  Forth Variables
; =====================================================================
var_state:
    .dq 0
var_base:
    .dq 10
var_here:
    .dq 0
var_latest:
    .dq 0
; UART_CAPS captured once at boot. Bit 0 selects the emulator's host-side
; TX-ring batching extension; zero selects architectural TX_READY/TX_DATA.
var_uart_caps:
    .dq 0
; Optional external dictionary interval.  A zero limit disables the interval;
; DICT-BOUNDS! publishes only a validated pair.  Keep these cells after
; var_latest so KDOS's historical STATE+24 var_latest ABI remains intact.
var_dict_base:
    .dq 0
var_dict_limit:
    .dq 0
var_dict_fault_xt:
    .dq 0
var_fault_xt:
    .dq 0
var_quit_xt:
    .dq 0
var_kernel_compiling:
    .dq 0
var_kernel_saved_here:
    .dq 0
str_krn_forbidden:
    .asciiz "kernel forbids word\r\n"
str_krn_not_compiling:
    .asciiz ";KERNEL outside KERNEL:\r\n"
; Caller-backed open-addressed dictionary index state.  Flags use the public
; DICT-INDEX@ bit assignments documented by w_dict_index_store above.
var_dict_index_base:
    .dq 0
var_dict_index_slots:
    .dq 0
var_dict_index_count:
    .dq 0
var_dict_index_flags:
    .dq 0
var_dict_index_epoch:
    .dq 0                         ; private seqlock epoch: even=stable, odd=writer
; DICT-INDEX-NOTIFY! state.  A zero xt is disarmed.
var_dict_index_notify_count:
    .dq 0
var_dict_index_notify_xt:
    .dq 0
var_crc_owner_base:
    .dq 0                         ; topology-sized records begin at dict_free
var_stack_fault_base:
    .dq 0                         ; topology-sized stack-fault records in boot arena
var_fg_ds_floor:
    .dq 0                         ; core 0 foreground DS_FLOOR
var_fg_ds_top:
    .dq 0                         ; core 0 foreground DS_TOP
var_fg_rs_floor:
    .dq 0                         ; core 0 foreground active RS_FLOOR
var_fg_rs_top:
    .dq 0                         ; core 0 foreground RS_TOP
var_fg_rs_floor_base:
    .dq 0                         ; core 0 foreground layout RS_FLOOR
var_crypto_owner_core:
    .dq 0xFFFFFFFFFFFFFFFF        ; UINT64_MAX means unowned
var_crypto_owner_task:
    .dq 0
var_crypto_owner_kind:
    .dq 0                         ; 0 none, 1 sponge, 2 raw, 3 WOTS
var_crypto_mode:
    .dq 0
var_crypto_phase:
    .dq 0                         ; 0 idle, 1 absorb, 2 squeeze
var_crypto_window_offset:
    .dq 0                         ; next byte in the stable 64-byte window
crypto_scratch:
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0       ; private 200-byte staging area
var_kernel_data_end:
    .dq 0                         ; first caller-manageable Bank 0 byte
var_to_in:
    .dq 0
var_tib_len:
    .dq 0
var_word_addr:
    .dq 0
var_word_len:
    .dq 0

; Checked EVALUATE result and source diagnostics.  EVAL-LINE is one-based
; caller context; EVAL-COLUMN is a zero-based byte offset in the line.
var_eval_status:
    .dq 0
var_eval_line:
    .dq 0
var_eval_column:
    .dq 0
var_eval_token_len:
    .dq 0
var_eval_throw:
    .dq 0                         ; source-level THROW caught by KDOS wrapper
var_compile_active:
    .dq 0                         ; inside : or :NONAME, even while [ is active

; FSLOAD line tracking — used for error context
var_fsload_line:
    .dq 0

; The MMIO base of the storage controller the checked disk routines address.
; Written only while FS lock 2 is held, by the routine that took the lock.
var_disk_base:
    .dq 0xFFFF_FF00_0000_0200

; Validated MP64FS geometry and metadata buffers.  FSLOAD and autoboot share
; the same bounded reader and reject the directory before using any entry.
var_mp64fs_total:
    .dd 0
var_mp64fs_data_start:
    .dw 0
    .dw 0                    ; align following pointers
var_mp64fs_media_gen:
    .dd 0
    .dd 0                    ; align following pointers
var_mp64fs_dir_buf:
    .dq 0
var_mp64fs_bmap_buf:
    .dq 0
var_mp64fs_entry:
    .dq 0
var_mp64fs_primary_count:
    .dw 0
var_mp64fs_secondary_start:
    .dw 0
var_mp64fs_secondary_count:
    .dw 0
var_mp64fs_scan_index:
    .dw 0

; EVALUATE nesting depth — prevents unbounded RSP growth
var_eval_depth:
    .dq 0

; How often LATEST! and DICT-ROLLBACK have taken entries out of the
; dictionary.  TOKEN-REPLAY holds entry addresses in its table and ends when
; this count moves under it.
var_dict_unlinks:
    .dq 0

; The identity of what booted (BOOT-ID); zero until it is known.  The
; second cell is nonzero once the identity is fixed for this boot.
var_boot_id:
    .dq 0
var_boot_file_seen:
    .dq 0

; Bounded output capture state (OUT-CAPTURE-START / OUT-CAPTURE-END).
var_out_cap_active:
    .dq 0
var_out_cap_buf:
    .dq 0
var_out_cap_max:
    .dq 0
var_out_cap_len:
    .dq 0

; On-machine token-stream recorder state (TOKEN-REC-START / TOKEN-REC-END).
var_tokrec_active:
    .dq 0
var_tokrec_buf:
    .dq 0
var_tokrec_cap:
    .dq 0
var_tokrec_pos:
    .dq 0
var_tokrec_overflow:
    .dq 0
var_tokrec_depth:
    .dq 0
var_tokrec_unlinks:
    .dq 0
var_tokrec_last_line:
    .dq 0
var_tokrec_skip_flag:
    .dq 0
var_tokrec_cand:
    .dq 0
var_tokrec_entry:
    .dq 0
var_tokrec_to_in:
    .dq 0
var_tokrec_latest:
    .dq 0
var_tokrec_wlen:
    .dq 0
var_tokrec_tlen:
    .dq 0
var_tokrec_num:
    .dq 0
tokrec_name_buf:
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0

; Each active EVALUATE frame owns a complete copy of its caller's input
; context.  These arrays are indexed by the frame's zero-based depth.  They
; live outside the CPU stacks so KDOS CATCH/THROW can unwind RSP and still ask
; EVALUATOR-UNWIND to reconstruct every abandoned input frame exactly.
eval_saved_to_in:
    .dq 0, 0, 0, 0, 0, 0, 0, 0
    .dq 0, 0, 0, 0, 0, 0, 0, 0
eval_saved_tib_len:
    .dq 0, 0, 0, 0, 0, 0, 0, 0
    .dq 0, 0, 0, 0, 0, 0, 0, 0

; Interpret-mode IF support — temporary compilation
var_interp_if_depth:
    .dq 0                     ; nesting depth (0 = not in temp IF block)
var_interp_if_start:
    .dq 0                     ; HERE value at start of outermost temp IF

; Anonymous definition state (:NONAME, [: ;] quotations)
var_noname_flag:
    .dq 0                     ; 1 while compiling (or just finished) :NONAME
var_noname_xt:
    .dq 0                     ; XT of current :NONAME body (for RECURSE)
var_def_entry:
    .dq 0                     ; entry : built, published by ; (0 = none)
var_quot_depth:
    .dq 0                     ; nesting depth of [: ... ;] quotations

; [IF]/[ELSE] skip-mode nesting depth (avoids R10 clobber by print_str)
var_cond_depth:
    .dq 0

; [IF]/[ELSE] skip-mode type for cross-EVALUATE resumption
;   0 = not skipping, 1 = [IF]-skip (stops at [ELSE] or [THEN]),
;   2 = [ELSE]-skip (stops only at [THEN])
var_cond_skip_type:
    .dq 0

; LEAVE tracking — used by DO/?DO/LEAVE/LOOP at compile time.
; Fixups form one bounded stack.  Each nested loop records its base, appends
; at most eight entries (including ?DO's implicit zero-trip branch), and
; resolves only [base, count) when it closes.  128 entries retain the prior
; eight-fixup allowance across sixteen fully populated nested scopes.
var_leave_count:
    .dq 0                              ; next shared-stack slot
var_leave_base:
    .dq 0                              ; current loop's first slot
var_leave_fixups:
    .dq 0, 0, 0, 0, 0, 0, 0, 0
    .dq 0, 0, 0, 0, 0, 0, 0, 0
    .dq 0, 0, 0, 0, 0, 0, 0, 0
    .dq 0, 0, 0, 0, 0, 0, 0, 0
    .dq 0, 0, 0, 0, 0, 0, 0, 0
    .dq 0, 0, 0, 0, 0, 0, 0, 0
    .dq 0, 0, 0, 0, 0, 0, 0, 0
    .dq 0, 0, 0, 0, 0, 0, 0, 0
    .dq 0, 0, 0, 0, 0, 0, 0, 0
    .dq 0, 0, 0, 0, 0, 0, 0, 0
    .dq 0, 0, 0, 0, 0, 0, 0, 0
    .dq 0, 0, 0, 0, 0, 0, 0, 0
    .dq 0, 0, 0, 0, 0, 0, 0, 0
    .dq 0, 0, 0, 0, 0, 0, 0, 0
    .dq 0, 0, 0, 0, 0, 0, 0, 0
    .dq 0, 0, 0, 0, 0, 0, 0, 0

; JIT compiler state
var_jit_enabled:
    .dq 0                             ; 0 = off (default), enable with JIT-ON
var_jit_inlines:
    .dq 0                             ; count of inlined words
var_jit_bytes_saved:
    .dq 0                             ; total bytes saved by inlining
var_jit_folds:
    .dq 0                             ; count of literal folds
var_jit_peepholes:
    .dq 0                             ; count of bigram peepholes
var_jit_last_type:
    .dq 0                             ; peephole state: 0=none 1=lit 2=prim
var_jit_last_value:
    .dq 0                             ; literal value or entry addr
var_jit_last_here:
    .dq 0                             ; HERE before last emission

; Relocation tracking — records byte offsets of address-carrying LDI64 immediates
var_reloc_active:
    .dq 0                             ; 0 = off, nonzero = tracking active
var_reloc_count:
    .dq 0                             ; immediates counted, kept or not
var_reloc_buf:
    .dq 0                             ; pointer to user-allocated relocation buffer
var_reloc_cap:
    .dq 0                             ; entries the buffer at var_reloc_buf holds

; Cooperative multitasking state  [Phase 8]
; 4-task model: Task 0 = REPL (R3), Tasks 1–3 = background slots.
; All tasks run with PSEL=3 (required by Phase 3 NEXT handler).
; PAUSE dispatches via "mov r3, <task_pc>" and tasks yield via "sep r20".
var_task_index:
    .dq 0                             ; last-run slot / round-robin cursor
var_task_active:
    .dq 0                             ; executing slot (0 foreground, 1–3 bg)
; Task PC array — slot 0 is unused (Task 0 = R3, always active)
var_task_pcs:
    .dq 0                             ; [0] placeholder (Task 0 uses R3)
    .dq 0                             ; [1] Task 1 continuation (0 = idle)
    .dq 0                             ; [2] Task 2 continuation (0 = idle)
    .dq 0                             ; [3] Task 3 continuation (0 = idle)
; Task DSP array — slot 0 unused
var_task_dsps:
    .dq 0                             ; [0] placeholder
    .dq 0                             ; [1] Task 1 saved DSP
    .dq 0                             ; [2] Task 2 saved DSP
    .dq 0                             ; [3] Task 3 saved DSP
; Task RSP array — slot 0 unused
var_task_rsps:
    .dq 0                             ; [0] placeholder
    .dq 0                             ; [1] Task 1 saved RSP
    .dq 0                             ; [2] Task 2 saved RSP
    .dq 0                             ; [3] Task 3 saved RSP
var_task0_rsp:
    .dq 0                             ; Task 0 saved RSP (during PAUSE)

; Task 1 dedicated stacks — 384 bytes each (16-cell reserve + 32 usable cells)
task1_dstack:
    .dq 0, 0, 0, 0, 0, 0, 0, 0
    .dq 0, 0, 0, 0, 0, 0, 0, 0
task1_dstack_floor:
    .dq 0, 0, 0, 0, 0, 0, 0, 0
    .dq 0, 0, 0, 0, 0, 0, 0, 0
    .dq 0, 0, 0, 0, 0, 0, 0, 0
    .dq 0, 0, 0, 0, 0, 0, 0, 0
task1_dstack_top:
task1_rstack:
    .dq 0, 0, 0, 0, 0, 0, 0, 0
    .dq 0, 0, 0, 0, 0, 0, 0, 0
task1_rstack_floor:
    .dq 0, 0, 0, 0, 0, 0, 0, 0
    .dq 0, 0, 0, 0, 0, 0, 0, 0
    .dq 0, 0, 0, 0, 0, 0, 0, 0
    .dq 0, 0, 0, 0, 0, 0, 0, 0
task1_rstack_top:

; Task 2 dedicated stacks — 384 bytes each (16-cell reserve + 32 usable cells)
task2_dstack:
    .dq 0, 0, 0, 0, 0, 0, 0, 0
    .dq 0, 0, 0, 0, 0, 0, 0, 0
task2_dstack_floor:
    .dq 0, 0, 0, 0, 0, 0, 0, 0
    .dq 0, 0, 0, 0, 0, 0, 0, 0
    .dq 0, 0, 0, 0, 0, 0, 0, 0
    .dq 0, 0, 0, 0, 0, 0, 0, 0
task2_dstack_top:
task2_rstack:
    .dq 0, 0, 0, 0, 0, 0, 0, 0
    .dq 0, 0, 0, 0, 0, 0, 0, 0
task2_rstack_floor:
    .dq 0, 0, 0, 0, 0, 0, 0, 0
    .dq 0, 0, 0, 0, 0, 0, 0, 0
    .dq 0, 0, 0, 0, 0, 0, 0, 0
    .dq 0, 0, 0, 0, 0, 0, 0, 0
task2_rstack_top:

; Task 3 dedicated stacks — 384 bytes each (16-cell reserve + 32 usable cells)
task3_dstack:
    .dq 0, 0, 0, 0, 0, 0, 0, 0
    .dq 0, 0, 0, 0, 0, 0, 0, 0
task3_dstack_floor:
    .dq 0, 0, 0, 0, 0, 0, 0, 0
    .dq 0, 0, 0, 0, 0, 0, 0, 0
    .dq 0, 0, 0, 0, 0, 0, 0, 0
    .dq 0, 0, 0, 0, 0, 0, 0, 0
task3_dstack_top:
task3_rstack:
    .dq 0, 0, 0, 0, 0, 0, 0, 0
    .dq 0, 0, 0, 0, 0, 0, 0, 0
task3_rstack_floor:
    .dq 0, 0, 0, 0, 0, 0, 0, 0
    .dq 0, 0, 0, 0, 0, 0, 0, 0
    .dq 0, 0, 0, 0, 0, 0, 0, 0
    .dq 0, 0, 0, 0, 0, 0, 0, 0
task3_rstack_top:

; =====================================================================
;  String Constants
; =====================================================================
str_banner:
    .asciiz "\nMegapad-64 Forth BIOS v1.0\nRAM: "
str_bytes_ram:
    .asciiz " bytes\n"
str_ok:
    .asciiz " ok\n"
str_undefined:
    .asciiz " ? (not found)\n"
str_bye:
    .asciiz "Bye!\n"
str_stk_hdr:
    .asciiz "> "

str_ti_mode:
    .asciiz "TMODE="
str_ti_ctrl:
    .asciiz " TCTRL="
str_ti_src0:
    .asciiz "SRC0="
str_ti_src1:
    .asciiz " SRC1="
str_ti_dst:
    .asciiz " DST="
str_ti_acc:
    .asciiz "ACC: "

str_no_name:
    .asciiz " name expected\n"
str_name_too_long:
    .asciiz "dictionary name exceeds 127 bytes\n"

str_line_prefix:
    .asciiz "  line "
str_colon_space:
    .asciiz ": "
str_compile_only:
    .asciiz "compile-only word\n"
str_eval_depth:
    .asciiz "EVALUATE depth limit exceeded\n"
str_eval_length:
    .asciiz "EVALUATE input exceeds 255 bytes\n"
str_token_bad:
    .asciiz "token stream is malformed\n"
str_token_mismatch:
    .asciiz "token stream does not match this system\n"
str_dict_full:
    .asciiz "Dictionary full\n"
str_dict_overflow:
    .asciiz "dictionary overflow\n"

str_imm_noname:
    .asciiz "IMMEDIATE after :NONAME\n"
str_to_not_value:
    .asciiz "TO requires a VALUE target, got "
str_recurse_no_def:
    .asciiz "RECURSE requires a colon definition\n"
str_no_task_slot:
    .asciiz "no such task slot\n"
str_nested_def:
    .asciiz "nested definition\n"
str_quot_mismatch:
    .asciiz "unmatched ;]\n"
str_semi_in_quot:
    .asciiz "; inside [: ... ;]\n"

str_fsload_no_disk:
    .asciiz "FSLOAD: no disk\n"
str_fsload_bad_dir:
    .asciiz "FSLOAD: invalid MP64FS\n"
str_fsload_too_large:
    .asciiz "FSLOAD: file exceeds RAM buffer\n"
str_fsload_io_error:
    .asciiz "FSLOAD: disk I/O failed\n"
str_fsload_err:
    .asciiz "FSLOAD: not found\n"

str_busfault:
    .asciiz "\n*** BUS FAULT @ "
str_privfault:
    .asciiz "\n*** PRIVILEGE FAULT @ "
str_fault_illegal:
    .asciiz "\n*** ILLEGAL INSTRUCTION"
str_fault_task_refused:
    .asciiz "\n*** PAUSE OR TASK-YIELD REFUSED"
str_fault_align:
    .asciiz "\n*** ALIGNMENT FAULT @ "
str_fault_divzero:
    .asciiz "\n*** DIVIDE BY ZERO"
str_fault_ds_overflow:
    .asciiz "\n*** DATA STACK OVERFLOW @ "
str_fault_ds_underflow:
    .asciiz "\n*** DATA STACK UNDERFLOW @ "
str_fault_rs_overflow:
    .asciiz "\n*** RETURN STACK OVERFLOW @ "
str_fault_rs_underflow:
    .asciiz "\n*** RETURN STACK UNDERFLOW @ "
str_fault_pc:
    .asciiz " PC="
str_fault_core:
    .asciiz " CORE="
str_fault_sep:
    .asciiz " SEP="
str_fault_t:
    .asciiz " T="
str_fault_buserr:
    .asciiz " ERR="
str_branch_overflow:
    .asciiz "Branch offset overflow\n"
str_leave_overflow:
    .asciiz "Too many LEAVEs (max 8)\n"

str_jit_hdr:
    .asciiz "JIT: 0x"
str_jit_mid1:
    .asciiz " inlines, 0x"
str_jit_mid2:
    .asciiz " folds, 0x"
str_jit_mid3:
    .asciiz " peepholes, 0x"
str_jit_tail:
    .asciiz " bytes saved\n"

; =====================================================================
;  IVT (Interrupt Vector Table)
; =====================================================================
ivt_table:
    .dq 0                            ; [0] RESET
    .dq 0                            ; [1] NMI
    .dq illegal_op_handler           ; [2] ILLEGAL OP
    .dq align_fault_handler          ; [3] ALIGN FAULT
    .dq div_zero_handler             ; [4] DIV ZERO
    .dq bus_fault_handler            ; [5] BUS FAULT
    .dq sw_trap_handler               ; [6] SW TRAP
    .dq 0                            ; [7] TIMER — installed by KDOS via ISR!
    .dq ipi_handler                  ; [8] IPI — inter-processor interrupt
    .dq 0                            ; [9] reserved
    .dq 0                            ; [10] reserved
    .dq stack_fault_handler          ; [11] STACK FAULT
    .dq 0                            ; [12] reserved
    .dq 0                            ; [13] reserved
    .dq 0                            ; [14] reserved
    .dq priv_fault_handler           ; [15] PRIVILEGE FAULT

; =====================================================================
;  S" interpret-mode transient buffer — 256 bytes
; =====================================================================
squote_buf:
    .db 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .db 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .db 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .db 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .db 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .db 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .db 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .db 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .db 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .db 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .db 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .db 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .db 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .db 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .db 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .db 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0

; =====================================================================
;  TIB (Text Input Buffer) — 256 bytes
; =====================================================================
tib_buffer:
    .db 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .db 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .db 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .db 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .db 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .db 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .db 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .db 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .db 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .db 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .db 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .db 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .db 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .db 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .db 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .db 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0

; =====================================================================
;  Nested EVALUATE caller TIB frames — 16 complete 256-byte snapshots
; =====================================================================
eval_saved_tib:
    .dq 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0
    .dq 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0
    .dq 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0
    .dq 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0
    .dq 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0
    .dq 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0
    .dq 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0
    .dq 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0
    .dq 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0
    .dq 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0
    .dq 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0
    .dq 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0
    .dq 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0
    .dq 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0
    .dq 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0
    .dq 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0
    .dq 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0
    .dq 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0
    .dq 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0
    .dq 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0
    .dq 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0
    .dq 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0
    .dq 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0
    .dq 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0
    .dq 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0
    .dq 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0
    .dq 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0
    .dq 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0
    .dq 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0
    .dq 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0
    .dq 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0
    .dq 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0

; =====================================================================
;  Checked EVALUATE token diagnostic — stable across TIB restoration
; =====================================================================
eval_token_buffer:
    .dq 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0

; =====================================================================
;  sha256_contexts — 16 private, warm-boot-scrubbed streaming contexts
; =====================================================================
; 16 * 256 bytes = 512 qwords.
sha256_contexts:
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0

; =====================================================================
;  sha512_contexts — 16 private, warm-boot-scrubbed streaming contexts
; =====================================================================
; Each context is 512 bytes; see the SHA-512 implementation for its layout.
; Keeping the stride a power of two makes COREID indexing independent of
; caller-controlled state and gives every core distinct data/release/stage
; storage.
sha512_contexts:
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0

; =====================================================================
;  dict_pad — serialized definition-publisher scratch for DUPD
; =====================================================================
dict_pad:
    .db 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .db 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0

; =====================================================================
;  TX Ring Buffer — 4096-byte output buffer for batched UART TX.
;  Layout: +0 = head (8 bytes, 64-bit count of buffered bytes)
;          +8 = buf[4096] (data bytes)
;  R19 points here persistently.  Python reads this on TX_FLUSH.
; =====================================================================
tx_ring:
tx_ring_head:
    .dq 0
tx_ring_buf:
    ; 4096 bytes = 512 × .dq 0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
    .dq 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0

; --- Topology-sized private kernel data starts here at runtime ---
dict_free:
