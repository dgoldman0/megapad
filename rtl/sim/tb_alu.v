// SPDX-FileCopyrightText: 2025-2026 Daniel Goldman
// SPDX-License-Identifier: Apache-2.0
// ============================================================================
// tb_alu.v — Testbench for mp64_alu (combinational ALU, 16 ops)
// ============================================================================
`timescale 1ns / 1ps

`include "mp64_pkg.vh"

module tb_alu;

    `include "mp64_cpu_funcs.vh"

    reg  [3:0]  op;
    reg  [63:0] a, b;
    reg  [7:0]  flags_in;
    wire [63:0] result;
    wire [7:0]  flags_out;

    mp64_alu uut (
        .op       (op),
        .a        (a),
        .b        (b),
        .flags_in (flags_in),
        .result   (result),
        .flags_out(flags_out)
    );

    // Convenience: extract individual flags
    wire fz = flags_out[0];
    wire fc = flags_out[1];
    wire fn = flags_out[2];
    wire fv = flags_out[3];
    wire fp = flags_out[4];
    wire fg = flags_out[5];

    integer pass_count;
    integer fail_count;
    integer op_i, a_i, b_i, f_i, sweep_failures;
    reg [71:0] expected;

    // Operands at the edges of the unsigned and signed ranges.
    function [63:0] edge_value;
        input integer i;
        begin
            case (i)
                0:  edge_value = 64'd0;
                1:  edge_value = 64'd1;
                2:  edge_value = 64'd2;
                3:  edge_value = 64'd5;
                4:  edge_value = 64'h7F;
                5:  edge_value = 64'h80;
                6:  edge_value = 64'hFF;
                7:  edge_value = 64'h0123_4567_89AB_CDEF;
                8:  edge_value = 64'h7FFF_FFFF_FFFF_FFFE;
                9:  edge_value = 64'h7FFF_FFFF_FFFF_FFFF;
                10: edge_value = 64'h8000_0000_0000_0000;
                11: edge_value = 64'h8000_0000_0000_0001;
                12: edge_value = 64'hFFFF_FFFF_FFFF_FFFE;
                default: edge_value = 64'hFFFF_FFFF_FFFF_FFFF;
            endcase
        end
    endfunction

    // Shift and rotate counts; the ALU uses the low six bits.
    function [63:0] shift_count;
        input integer i;
        begin
            case (i % 8)
                0: shift_count = 64'd0;
                1: shift_count = 64'd1;
                2: shift_count = 64'd4;
                3: shift_count = 64'd31;
                4: shift_count = 64'd63;
                5: shift_count = 64'd64;
                6: shift_count = 64'd65;
                default: shift_count = 64'hFFFF_FFFF_FFFF_FFC1;
            endcase
        end
    endfunction

    // FLAGS before the operation: all clear, C alone, and all but I set
    // with C set and clear.
    function [7:0] preset_flags;
        input integer i;
        begin
            case (i)
                0: preset_flags = 8'h00;
                1: preset_flags = 8'h02;
                2: preset_flags = 8'hBF;
                default: preset_flags = 8'hBD;
            endcase
        end
    endfunction

    // Full-precision reference: {FLAGS, result}.
    function [71:0] ref_alu;
        input [3:0]  fop;
        input [63:0] fa;
        input [63:0] fb;
        input [7:0]  fin;
        reg   [7:0]  f;
        reg   [63:0] r;
        reg   [66:0] usum;
        reg   signed [66:0] udiff, sx;
        reg   [64:0] wide;
        reg   [127:0] pair;
        reg   [63:0] first;
        reg          carry, borrow;
        reg   [5:0]  k;
        begin
            f = fin;
            r = 64'd0;
            carry = 1'b0;
            borrow = 1'b0;
            k = fb[5:0];
            first = fa;
            case (fop)
                ALU_ADD, ALU_ADC: begin
                    if (fop == ALU_ADC) carry = fin[1];
                    usum = {3'b000, fa} + {3'b000, fb} + {66'd0, carry};
                    sx = $signed({{3{fa[63]}}, fa}) +
                         $signed({{3{fb[63]}}, fb}) +
                         $signed({66'd0, carry});
                    r = usum[63:0];
                    f[1] = (usum[66:64] != 3'd0);
                    f[3] = (sx > 67'sd9223372036854775807) ||
                           (sx < -67'sd9223372036854775808);
                end
                ALU_SUB, ALU_CMP, ALU_SBB, ALU_NEG: begin
                    if (fop == ALU_SBB) borrow = ~fin[1];
                    if (fop == ALU_NEG) first = 64'd0;
                    udiff = $signed({3'b000, first}) -
                            $signed({3'b000, fb}) -
                            $signed({66'd0, borrow});
                    sx = $signed({{3{first[63]}}, first}) -
                         $signed({{3{fb[63]}}, fb}) -
                         $signed({66'd0, borrow});
                    r = udiff[63:0];
                    f[1] = (udiff >= 0);                  // no borrow
                    f[3] = (sx > 67'sd9223372036854775807) ||
                           (sx < -67'sd9223372036854775808);
                    if (fop == ALU_CMP) f[5] = (fa > fb);
                end
                ALU_AND: begin r = fa & fb; f[1] = 1'b0; f[3] = 1'b0; end
                ALU_OR:  begin r = fa | fb; f[1] = 1'b0; f[3] = 1'b0; end
                ALU_XOR: begin r = fa ^ fb; f[1] = 1'b0; f[3] = 1'b0; end
                ALU_NOT: begin r = ~fb;     f[1] = 1'b0; f[3] = 1'b0; end
                ALU_MOV: r = fb;
                ALU_SHL: begin
                    wide = {1'b0, fa} << k;
                    r = wide[63:0];
                    f[1] = (k != 6'd0) ? wide[64] : 1'b0;
                end
                ALU_SHR: begin
                    wide = {fa, 1'b0} >> k;
                    r = wide[64:1];
                    f[1] = (k != 6'd0) ? wide[0] : 1'b0;
                end
                ALU_SAR: begin
                    wide = $signed({fa, 1'b0}) >>> k;
                    r = wide[64:1];
                    f[1] = (k != 6'd0) ? wide[0] : 1'b0;
                end
                ALU_ROL: begin
                    pair = {fa, fa} << k;
                    r = pair[127:64];
                end
                default: begin                        // ALU_ROR
                    pair = {fa, fa} >> k;
                    r = pair[63:0];
                end
            endcase
            if (fop != ALU_MOV) begin
                f[0] = (r == 64'd0);
                f[2] = r[63];
                f[4] = ~^r[7:0];
            end
            ref_alu = {f, r};
        end
    endfunction

    task check;
        input [255:0] label;
        input [63:0]  expected_result;
        input [7:0]   expected_flags_mask;  // which flag bits to check
        input [7:0]   expected_flags_val;   // expected values for those bits
        begin
            #1; // let combinational settle
            if (result !== expected_result) begin
                $display("FAIL [%0s]: result=%h expected=%h",
                         label, result, expected_result);
                fail_count = fail_count + 1;
            end else if ((flags_out & expected_flags_mask) !== expected_flags_val) begin
                $display("FAIL [%0s]: flags=%b expected=%b (mask=%b)",
                         label, flags_out, expected_flags_val, expected_flags_mask);
                fail_count = fail_count + 1;
            end else begin
                pass_count = pass_count + 1;
            end
        end
    endtask

    initial begin
        $dumpfile("tb_alu.vcd");
        $dumpvars(0, tb_alu);

        pass_count = 0;
        fail_count = 0;
        flags_in   = 8'h00;

        // ================================================================
        // 1. ADD
        // ================================================================
        op = ALU_ADD; a = 64'd100; b = 64'd200;
        check("ADD basic", 64'd300,
              8'b00000111, 8'b00000000);  // Z=0, C=0, N=0

        op = ALU_ADD; a = 64'hFFFF_FFFF_FFFF_FFFF; b = 64'd1;
        check("ADD overflow", 64'd0,
              8'b00000011, 8'b00000011);  // Z=1, C=1

        op = ALU_ADD; a = 64'h7FFF_FFFF_FFFF_FFFF; b = 64'd1;
        check("ADD signed overflow", 64'h8000_0000_0000_0000,
              8'b00001110, 8'b00001100);  // V=1, N=1, C=0

        // ================================================================
        // 2. SUB
        // ================================================================
        op = ALU_SUB; a = 64'd300; b = 64'd100;
        check("SUB basic", 64'd200,
              8'b00100011, 8'b00000010);  // Z=0, C=1(no borrow), G kept 0

        op = ALU_SUB; a = 64'd100; b = 64'd100;
        check("SUB equal", 64'd0,
              8'b00100011, 8'b00000011);  // Z=1, C=1(a>=b), G=0

        op = ALU_SUB; a = 64'd50; b = 64'd100;
        check("SUB borrow", 64'hFFFF_FFFF_FFFF_FFCE,
              8'b00100111, 8'b00000100);  // Z=0, C=0(borrow), N=1, G=0

        // ================================================================
        // 3. AND
        // ================================================================
        op = ALU_AND; a = 64'hFF00_FF00_FF00_FF00; b = 64'h0F0F_0F0F_0F0F_0F0F;
        check("AND basic", 64'h0F00_0F00_0F00_0F00,
              8'b00001011, 8'b00000000);  // C=0, V=0, Z=0

        op = ALU_AND; a = 64'hAAAA; b = 64'h5555;
        check("AND zero", 64'd0,
              8'b00000001, 8'b00000001);  // Z=1

        // ================================================================
        // 4. OR
        // ================================================================
        op = ALU_OR; a = 64'hFF00_0000_0000_0000; b = 64'h00FF_0000_0000_0000;
        check("OR basic", 64'hFFFF_0000_0000_0000,
              8'b00000101, 8'b00000100);  // N=1, Z=0

        // ================================================================
        // 5. XOR
        // ================================================================
        op = ALU_XOR; a = 64'hDEAD_BEEF_CAFE_BABE; b = 64'hDEAD_BEEF_CAFE_BABE;
        check("XOR self", 64'd0,
              8'b00000001, 8'b00000001);  // Z=1

        op = ALU_XOR; a = 64'hFFFF_FFFF_FFFF_FFFF; b = 64'd0;
        check("XOR allones", 64'hFFFF_FFFF_FFFF_FFFF,
              8'b00000101, 8'b00000100);  // N=1, Z=0

        // ================================================================
        // 6. MOV
        // ================================================================
        // MOV changes no flag (ISA table): every bit passes through.
        flags_in = 8'h3D;
        op = ALU_MOV; a = 64'hDEAD; b = 64'hBEEF;
        check("MOV keeps every flag", 64'hBEEF,
              8'b11111111, 8'h3D);
        flags_in = 8'h00;
        op = ALU_MOV; a = 64'hDEAD; b = 64'd0;
        check("MOV of zero sets no Z", 64'd0,
              8'b11111111, 8'h00);

        // ================================================================
        // 7. NOT
        // ================================================================
        op = ALU_NOT; a = 64'd0; b = 64'hFFFF_FFFF_FFFF_FFFF;
        check("NOT allones", 64'd0,
              8'b00001011, 8'b00000001);  // Z=1, C=0, V=0

        op = ALU_NOT; a = 64'd0; b = 64'd0;
        check("NOT zero", 64'hFFFF_FFFF_FFFF_FFFF,
              8'b00000001, 8'b00000000);  // Z=0

        // ================================================================
        // 8. NEG
        // ================================================================
        // NEG is the subtraction 0 - Rs: C (no borrow) only for Rs = 0,
        // V only for the most negative value.
        op = ALU_NEG; a = 64'd0; b = 64'd1;
        check("NEG 1", 64'hFFFF_FFFF_FFFF_FFFF,
              8'b00001111, 8'b00000100);  // C=0 (borrow), N=1, V=0

        op = ALU_NEG; a = 64'd0; b = 64'd0;
        check("NEG 0", 64'd0,
              8'b00001011, 8'b00000011);  // C=1 (no borrow), Z=1, V=0

        op = ALU_NEG; a = 64'd0; b = 64'h8000_0000_0000_0000;
        check("NEG min", 64'h8000_0000_0000_0000,
              8'b00001110, 8'b00001100);  // C=0, N=1, V=1

        // ================================================================
        // 9. SHL
        // ================================================================
        op = ALU_SHL; a = 64'd1; b = 64'd63;
        check("SHL 1<<63", 64'h8000_0000_0000_0000,
              8'b00000101, 8'b00000100);  // N=1

        op = ALU_SHL; a = 64'hFFFF_FFFF_FFFF_FFFF; b = 64'd1;
        check("SHL allones by 1", 64'hFFFF_FFFF_FFFF_FFFE,
              8'b00000010, 8'b00000010);  // C=1 (msb shifted out)

        op = ALU_SHL; a = 64'h0000_0000_0000_0001; b = 64'd0;
        check("SHL by 0", 64'd1,
              8'b00000010, 8'b00000000);  // C=0 (shift by 0)

        // ================================================================
        // 10. SHR
        // ================================================================
        op = ALU_SHR; a = 64'h8000_0000_0000_0000; b = 64'd63;
        check("SHR 63", 64'd1,
              8'b00000001, 8'b00000000);  // Z=0

        op = ALU_SHR; a = 64'hFFFF_FFFF_FFFF_FFFF; b = 64'd1;
        check("SHR allones by 1", 64'h7FFF_FFFF_FFFF_FFFF,
              8'b00000010, 8'b00000010);  // C=1 (lsb shifted out)

        // ================================================================
        // 11. SAR (arithmetic right shift)
        // ================================================================
        op = ALU_SAR; a = 64'h8000_0000_0000_0000; b = 64'd63;
        check("SAR neg>>63", 64'hFFFF_FFFF_FFFF_FFFF,
              8'b00000101, 8'b00000100);  // N=1

        op = ALU_SAR; a = 64'h7FFF_FFFF_FFFF_FFFF; b = 64'd1;
        check("SAR pos>>1", 64'h3FFF_FFFF_FFFF_FFFF,
              8'b00000011, 8'b00000010);  // C=1 (bit 0 was 1)

        // ================================================================
        // 12. CMP (like SUB but result not written, only flags)
        // ================================================================
        op = ALU_CMP; a = 64'd42; b = 64'd42;
        check("CMP equal", 64'd0,
              8'b00100011, 8'b00000011);  // Z=1, C=1(no borrow), G=0

        op = ALU_CMP; a = 64'd100; b = 64'd50;
        check("CMP greater", 64'd50,
              8'b00100011, 8'b00100010);  // Z=0, C=1, G=1

        op = ALU_CMP; a = 64'd10; b = 64'd100;
        check("CMP less", 64'hFFFF_FFFF_FFFF_FFA6,
              8'b00100111, 8'b00000100);  // Z=0, C=0, N=1, G=0

        // ================================================================
        // 13. ADC (add with carry)
        // ================================================================
        flags_in = 8'h02; // C=1
        op = ALU_ADC; a = 64'd10; b = 64'd20;
        check("ADC with carry", 64'd31,
              8'b00000011, 8'b00000000);  // Z=0, C=0

        flags_in = 8'h00; // C=0
        op = ALU_ADC; a = 64'd10; b = 64'd20;
        check("ADC no carry", 64'd30,
              8'b00000011, 8'b00000000);

        flags_in = 8'h02; // C=1
        op = ALU_ADC; a = 64'hFFFF_FFFF_FFFF_FFFF; b = 64'd0;
        check("ADC max+carry", 64'd0,
              8'b00000011, 8'b00000011);  // Z=1, C=1

        // ================================================================
        // 14. SBB (subtract with borrow)
        // ================================================================
        flags_in = 8'h02; // C=1 → no borrow
        op = ALU_SBB; a = 64'd100; b = 64'd50;
        check("SBB no borrow", 64'd50,
              8'b00000010, 8'b00000010);  // C=1

        flags_in = 8'h00; // C=0 → borrow
        op = ALU_SBB; a = 64'd100; b = 64'd50;
        check("SBB with borrow", 64'd49,
              8'b00000010, 8'b00000010);  // C=1

        flags_in = 8'h00; // C=0 → borrow
        op = ALU_SBB; a = 64'd0; b = 64'd0;
        check("SBB 0-0-1", 64'hFFFF_FFFF_FFFF_FFFF,
              8'b00000010, 8'b00000000);  // C=0 (borrow occurred)

        // ================================================================
        // 15. ROL (rotate left)
        // ================================================================
        flags_in = 8'h00;
        op = ALU_ROL; a = 64'h8000_0000_0000_0001; b = 64'd1;
        check("ROL by 1", 64'h0000_0000_0000_0003,
              8'b00000001, 8'b00000000);  // Z=0

        op = ALU_ROL; a = 64'hDEAD_BEEF_CAFE_BABE; b = 64'd0;
        check("ROL by 0", 64'hDEAD_BEEF_CAFE_BABE,
              8'b00000001, 8'b00000000);

        op = ALU_ROL; a = 64'h0000_0000_0000_0001; b = 64'd32;
        check("ROL by 32", 64'h0000_0001_0000_0000,
              8'b00000001, 8'b00000000);

        // ================================================================
        // 16. ROR (rotate right)
        // ================================================================
        op = ALU_ROR; a = 64'h0000_0000_0000_0003; b = 64'd1;
        check("ROR by 1", 64'h8000_0000_0000_0001,
              8'b00000101, 8'b00000100);  // N=1

        op = ALU_ROR; a = 64'hAAAA_AAAA_AAAA_AAAA; b = 64'd0;
        check("ROR by 0", 64'hAAAA_AAAA_AAAA_AAAA,
              8'b00000001, 8'b00000000);

        // ================================================================
        // 17. Flag pass-through (S and I bits)
        // ================================================================
        flags_in = 8'hC0; // S=1, I=1
        op = ALU_ADD; a = 64'd1; b = 64'd2;
        check("S+I pass-through", 64'd3,
              8'b11000000, 8'b11000000);  // S and I preserved

        // ================================================================
        // 18. P flag (parity)
        // ================================================================
        flags_in = 8'h00;
        op = ALU_ADD; a = 64'd0; b = 64'd0;
        check("P flag zero", 64'd0,
              8'b00010001, 8'b00010001);  // Z=1, P=1 (even parity of 0x00)

        op = ALU_ADD; a = 64'd0; b = 64'd1;
        check("P flag odd", 64'd1,
              8'b00010001, 8'b00000000);  // Z=0, P=0 (1 has odd parity)

        op = ALU_ADD; a = 64'd0; b = 64'd3;
        check("P flag 0x03", 64'd3,
              8'b00010000, 8'b00010000);  // P=1 (0x03 = 2 bits = even)

        // ================================================================
        // 19. Edge: 64-bit max values
        // ================================================================
        op = ALU_ADD; a = 64'h8000_0000_0000_0000; b = 64'h8000_0000_0000_0000;
        check("ADD two negmax", 64'd0,
              8'b00001011, 8'b00001011);  // Z=1, C=1, V=1

        op = ALU_SUB; a = 64'h8000_0000_0000_0000; b = 64'd1;
        check("SUB negmax-1", 64'h7FFF_FFFF_FFFF_FFFF,
              8'b00101110, 8'b00001010);  // G kept 0, V=1, C=1

        // ================================================================
        // 20. Every operation against a full-precision reference
        // ================================================================
        // docs/isa-reference.md (Flags Register): C and V of the add and
        // subtract family come from the exact result, MOV changes no flag,
        // only CMP sets G.  ref_alu below restates that rule with 67-bit
        // arithmetic, independently of mp64_alu's formulas.
        sweep_failures = 0;
        for (op_i = 0; op_i < 16; op_i = op_i + 1)
          for (a_i = 0; a_i < 14; a_i = a_i + 1)
            for (b_i = 0; b_i < 14; b_i = b_i + 1)
              for (f_i = 0; f_i < 4; f_i = f_i + 1) begin
                op = op_i[3:0];
                a = edge_value(a_i);
                b = (op == ALU_SHL || op == ALU_SHR || op == ALU_SAR ||
                     op == ALU_ROL || op == ALU_ROR)
                    ? shift_count(b_i) : edge_value(b_i);
                flags_in = preset_flags(f_i);
                #1;
                expected = ref_alu(op, a, b, flags_in);
                if ({flags_out, result} !== expected) begin
                    if (sweep_failures < 12)
                        $display("FAIL [sweep op %0d a=%h b=%h fin=%h]: result=%h flags=%h expected result=%h flags=%h",
                                 op, a, b, flags_in, result, flags_out,
                                 expected[63:0], expected[71:64]);
                    sweep_failures = sweep_failures + 1;
                end
              end
        if (sweep_failures == 0) begin
            pass_count = pass_count + 1;
            $display("sweep: 16 ops x 14 x 14 operands x 4 flag settings match the reference");
        end else begin
            fail_count = fail_count + 1;
            $display("FAIL [sweep]: %0d mismatches", sweep_failures);
        end

        // ================================================================
        // Summary
        // ================================================================
        #10;
        $display("");
        $display("============================================");
        if (fail_count == 0)
            $display(" tb_alu: ALL %0d assertions PASSED", pass_count);
        else
            $display(" tb_alu: %0d PASSED, %0d FAILED", pass_count, fail_count);
        $display("============================================");
        if (fail_count != 0) $finish;
        $finish;
    end

endmodule
