        .section rodata

_aes_sbox:
        .array 0x63 0x7c 0x77 0x7b 0xf2 0x6b 0x6f 0xc5 0x30 0x01 0x67 0x2b 0xfe 0xd7 0xab 0x76
        .array 0xca 0x82 0xc9 0x7d 0xfa 0x59 0x47 0xf0 0xad 0xd4 0xa2 0xaf 0x9c 0xa4 0x72 0xc0
        .array 0xb7 0xfd 0x93 0x26 0x36 0x3f 0xf7 0xcc 0x34 0xa5 0xe5 0xf1 0x71 0xd8 0x31 0x15
        .array 0x04 0xc7 0x23 0xc3 0x18 0x96 0x05 0x9a 0x07 0x12 0x80 0xe2 0xeb 0x27 0xb2 0x75
        .array 0x09 0x83 0x2c 0x1a 0x1b 0x6e 0x5a 0xa0 0x52 0x3b 0xd6 0xb3 0x29 0xe3 0x2f 0x84
        .array 0x53 0xd1 0x00 0xed 0x20 0xfc 0xb1 0x5b 0x6a 0xcb 0xbe 0x39 0x4a 0x4c 0x58 0xcf
        .array 0xd0 0xef 0xaa 0xfb 0x43 0x4d 0x33 0x85 0x45 0xf9 0x02 0x7f 0x50 0x3c 0x9f 0xa8
        .array 0x51 0xa3 0x40 0x8f 0x92 0x9d 0x38 0xf5 0xbc 0xb6 0xda 0x21 0x10 0xff 0xf3 0xd2
        .array 0xcd 0x0c 0x13 0xec 0x5f 0x97 0x44 0x17 0xc4 0xa7 0x7e 0x3d 0x64 0x5d 0x19 0x73
        .array 0x60 0x81 0x4f 0xdc 0x22 0x2a 0x90 0x88 0x46 0xee 0xb8 0x14 0xde 0x5e 0x0b 0xdb
        .array 0xe0 0x32 0x3a 0x0a 0x49 0x06 0x24 0x5c 0xc2 0xd3 0xac 0x62 0x91 0x95 0xe4 0x79
        .array 0xe7 0xc8 0x37 0x6d 0x8d 0xd5 0x4e 0xa9 0x6c 0x56 0xf4 0xea 0x65 0x7a 0xae 0x08
        .array 0xba 0x78 0x25 0x2e 0x1c 0xa6 0xb4 0xc6 0xe8 0xdd 0x74 0x1f 0x4b 0xbd 0x8b 0x8a
        .array 0x70 0x3e 0xb5 0x66 0x48 0x03 0xf6 0x0e 0x61 0x35 0x57 0xb9 0x86 0xc1 0x1d 0x9e
        .array 0xe1 0xf8 0x98 0x11 0x69 0xd9 0x8e 0x94 0x9b 0x1e 0x87 0xe9 0xce 0x55 0x28 0xdf
        .array 0x8c 0xa1 0x89 0x0d 0xbf 0xe6 0x42 0x68 0x41 0x99 0x2d 0x0f 0xb0 0x54 0xbb 0x16

_aes_rcon:
        .array  0x00 0x01 0x02 0x04 0x08 0x10 0x20 0x40 0x80 0x1b 0x36


        .section text

        /*
        * _memcpy_min1_max256(p RAB, p RCD, p RT)
        */
_memcpy_min1_max256:
        PUSH RX

        SET2 REF _memcpy_min1_max256_loop
_memcpy_min1_max256_loop:
        LD RX RC +0
        ST RX RA +0
        SET RX 1
        ADD2 RAB RAB R0 RX
        ADD2 RCD RCD R0 RX
        SUB RT RT RX
        CMP R0 RT
        JMP BELOW REF
_memcpy_min1_max256_loop_end:

        POP RX
        RET


        /*
        * _memcmp_min1_max256(p RAB, p RCD, p RT)
        */
_memcmp_min1_max256:
        PUSH RX
        PUSH RY

        SET2 REF _memcmp_min1_max256_loop
_memcmp_min1_max256_loop:
        LD RX RA +0
        LD RY RC +0
        CMP RX RY
        JMPI NOT_EQUAL _memcmp_min1_max256_loop_end

        SET RX 1
        ADD2 RAB RAB R0 RX
        ADD2 RCD RCD R0 RX
        SUB RT RT RX
        CMP R0 RT
        JMP BELOW REF
_memcmp_min1_max256_loop_good:
        SET RT 0xFF
_memcmp_min1_max256_loop_end:

        POP RY
        POP RX
        RET


        /*
        * _aes_xtime(u RT) -> RT
        */
_aes_xtime:
        // RA = RT << 1
        ADD RA RT RT

        // RB = (RT >> 7) * 0x1b
        SET RC 0x80
        AND RB RT RC
        CMP RB RC
        JMPI EQUAL _aes_xtime_0x1b
_aes_xtime_0x00:
        SET RB 0x00
        GOTO _aes_xtime_end
_aes_xtime_0x1b:
        SET RB 0x1b
_aes_xtime_end:

        // return RA ^ RB
        XOR RT RA RB
        RET


        /*
        * aes_key_expansion(p RAB, p RCD)
        */
aes_key_expansion:
        PUSHS RADDR
        PUSH2 RUV
        PUSH2 RWX
        PUSH2 RYZ

        MOV2 RUV RAB
        MOV2 RWX RCD

        // Copy initial key
        MOV2 RAB RWX
        MOV2 RCD RUV
        SET RT 16
        CALL _memcpy_min1_max256

        // Allocate 4-byte temp buffer on the stack
        SET RT 4
        SALLOC RT

        // Loop for 4..43
        SET RZ 4
_aes_key_expansion_loop:
        // Copy round key values into temp buffer
        RSR SADDR RAB
        SET RT 1  // SADDR is the next free byte; the buffer starts at SADDR + 1
        ADD2 RAB RAB R0 RT
        SET RY 1
        SUB RD RZ RY
        ADD RD RD RD
        ADD RD RD RD
        ADD2 RCD RWX R0D
        SET RT 4
        CALL _memcpy_min1_max256

        // RotWord + SubWord + Rcon
        SET RY 0b11
        AND RY RZ RY
        CMP RY R0
        JMPI NOT_EQUAL _aes_key_expansion_loop_not_mod4
_aes_key_expansion_loop_mod4:
        RSR SADDR RAB
        SET RT 1
        ADD2 RAB RAB R0 RT
        SET2 RCD _aes_sbox

        LD RY RA +1
        ADD2 REF RCD R0Y
        LD RY RE +0
        CLR
        RRC RT RZ
        CLR
        RRC RT RT
        SET2 REF _aes_rcon
        ADD2 REF REF R0T
        LD RT RE +0
        XOR RY RY RT
        LD RT RA +0
        ST RY RA +0

        LD RY RA +2
        ADD2 REF RCD R0Y
        LD RY RE +0
        ST RY RA +1

        LD RY RA +3
        ADD2 REF RCD R0Y
        LD RY RE +0
        ST RY RA +2

        ADD2 REF RCD R0T
        LD RY RE +0
        ST RY RA +3
_aes_key_expansion_loop_not_mod4:

        SET RY 4
_aes_key_expansion_loop_update:
        SET RT 4
        SUB RB RZ RT
        ADD RB RB RB
        ADD RB RB RB
        ADD RB RB RY
        ADD2 RAB RWX R0B
        LD RE RA -1  // RY counts 4..1, so byte index is RY - 1

        RSR SADDR RCD
        ADD2 RCD RCD R0Y
        LD RF RC +0

        XOR RE RE RF

        SET RT 16
        ADD2 RAB RAB R0T
        ST RE RA -1

        DEC RY
        CMP R0 RY
        JMPI BELOW _aes_key_expansion_loop_update
_aes_key_expansion_loop_update_end:

        INC RZ
        SET RY 44
        CMP RZ RY
        JMPI BELOW _aes_key_expansion_loop
_aes_key_expansion_loop_end:

        // Deallocate the temp buffer from the stack
        SET RT 4
        SFREE RT

        POP2 RYZ
        POP2 RWX
        POP2 RUV
        POPS RADDR
        RET
        

        /*
        * _aes_add_round_key(p RAB, p RCD)
        */
_aes_add_round_key:
        PUSH RU
        PUSH RV

        SET2 REF _aes_add_round_key_loop
        SET RT 16
_aes_add_round_key_loop:
        LD RU RA +0
        LD RV RC +0
        XOR RU RU RV
        ST RU RA +0
        SET RV 1
        ADD2 RAB RAB R0 RV
        ADD2 RCD RCD R0 RV
        DEC RT
        CMP R0 RT
        JMP BELOW REF
_aes_add_round_key_loop_end:

        POP RV
        POP RU
        RET


        /*
        * _aes_sub_bytes(p RAB)
        */
_aes_sub_bytes:
        PUSH RU
        PUSH2 RWX

        SET2 RCD _aes_sbox
        SET2 REF _aes_sub_bytes_loop
        SET RT 16
_aes_sub_bytes_loop:
        LD RU RA +0
        ADD2 RWX RCD R0 RU
        LD RU RW +0
        ST RU RA +0
        SET RU 1
        ADD2 RAB RAB R0 RU
        DEC RT
        CMP R0 RT
        JMP BELOW REF
_aes_add_sub_bytes_end:

        POP2 RWX
        POP RU
        RET


        /*
        * _aes_shift_rows(p RAB)
        */
_aes_shift_rows:
        // RCD[i] = RAB[i + 8], so all 16 elements can be covered with these two
        // pointers and immediate address offsets up to +7
        SET RT 8
        ADD2 RCD RAB R0 RT

        // Shift row 1 left by 1
        LD RT RA +1                     // temp = rab[1]
        LD RE RA +5                     // rab[1] = rab[5]
        ST RE RA +1
        LD RE RC +1                     // rab[5] = rab[9]
        ST RE RA +5
        LD RE RC +5                     // rab[9] = rab[13]
        ST RE RC +1
        ST RT RC +5                     // rab[13] = temp        
        // Shift row 2 left by 2
        LD RT RA +2                     // temp = rab[2]
        LD RE RC +2                     // rab[2] = rab[10]
        ST RE RA +2
        ST RT RC +2                     // rab[10] = temp
        LD RT RA +6                     // temp = rab[6]
        LD RE RC +6                     // rab[6] = rab[14]
        ST RE RA +6
        ST RT RC +6                     // rab[14] = temp
        // Shift row 3 left by 3
        LD RT RC +7                     // temp = rab[15]
        LD RE RC +3                     // rab[15] = rab[11]
        ST RE RC +7
        LD RE RA +7                     // rab[11] = rab[7]
        ST RE RC +3
        LD RE RA +3                     // rab[7] = rab[3]
        ST RE RA +7
        ST RT RA +3                     // rab[3] = temp

        RET


        /*
        * _aes_mix_columns(p RAB)
        */
_aes_mix_columns:
        PUSHS RADDR
        PUSH2 RUV
        PUSH2 RWX
        PUSH2 RYZ

        MOV2 RUV RAB

        SET RT 0
_aes_mix_columns_loop:
        // Load state
        LD RW RU +0
        LD RX RU +1
        LD RY RU +2
        LD RZ RU +3

        // Compute XORs for state indices:
        //   RW = [0] ^ [1] ^ [2] ^ [3]
        //   RX = [0] ^ [1]
        //   RY = [0] ^ [3]
        //
        //   [0] ^ [1] = RX
        //   [1] ^ [2] = RW ^ RY
        //   [2] ^ [3] = RX ^ RW
        //   [3] ^ [0] = RY

        XOR RA RW RX
        XOR RA RA RY
        XOR RA RA RZ

        XOR RB RW RX

        XOR RC RW RZ

        MOV RW RA
        MOV RX RB
        MOV RY RC

        // Set updated state
        PUSH RT

        MOV RT RX
        CALL _aes_xtime
        LD RA RU +0
        XOR RT RT RW
        XOR RA RA RT
        ST RA RU +0

        XOR RT RW RY
        CALL _aes_xtime
        LD RA RU +1
        XOR RT RT RW
        XOR RA RA RT
        ST RA RU +1

        XOR RT RX RW
        CALL _aes_xtime
        LD RA RU +2
        XOR RT RT RW
        XOR RA RA RT
        ST RA RU +2

        MOV RT RY
        CALL _aes_xtime
        LD RA RU +3
        XOR RT RT RW
        XOR RA RA RT
        ST RA RU +3

        // Restore and update loop counter
        POP RT
        SET RB 4  // Advance to the next column
        ADD2 RUV RUV R0 RB
        INC RT
        SET RSCRATCH0 4
        CMP RT RSCRATCH0
        JMPI BELOW _aes_mix_columns_loop
_aes_mix_columns_loop_end:

        POP2 RYZ
        POP2 RWX
        POP2 RUV
        POPS RADDR
        RET


        /*
        * aes_encrypt_block(p RAB, p RCD, p REF)
        */
aes_encrypt_block:
        PUSHS RADDR
        PUSH2 RUV
        PUSH2 RWX
        PUSH2 RYZ

        MOV2 RUV RAB
        MOV2 RWX RCD
        MOV2 RYZ REF

        // Allocate the 16-byte state on the stack
        SET RT 16
        SALLOC RT

        // RAB = state (first byte is SADDR + 1)
        RSR SADDR RAB
        SET RT 1
        ADD2 RAB RAB R0 RT
        SET RT 16
        MOV2 RCD RUV
        CALL _memcpy_min1_max256

        // The block input pointer is not needed anymore, so set RUV to the state pointer.
        // Also push the block output pointer to the stack, since it isn't needed for a while
        RSR SADDR RUV
        SET RT 1
        ADD2 RUV RUV R0 RT
        PUSH2 RYZ

        // Setup for the rounds
        MOV2 RAB RUV
        MOV2 RCD RWX
        CALL _aes_add_round_key

        // Each of the main 10 rounds with MixColumns. RY is round * 16
        SET RY 16
_aes_encrypt_block_loop:
        MOV2 RAB RUV
        CALL _aes_sub_bytes

        MOV2 RAB RUV
        CALL _aes_shift_rows

        MOV2 RAB RUV
        CALL _aes_mix_columns

        MOV2 RAB RUV
        ADD2 RCD RWX R0 RY
        CALL _aes_add_round_key

        SET RZ 16
        ADD RY RY RZ
        SET RZ 160  // Termination when round = 10 ==> round * 16 = 160
        CMP RY RZ
        JMPI BELOW _aes_encrypt_block_loop
_aes_encrypt_block_loop_end:

        // Final round without MixColumns
        MOV2 RAB RUV
        CALL _aes_sub_bytes

        MOV2 RAB RUV
        CALL _aes_shift_rows

        MOV2 RAB RUV
        ADD2 RCD RWX R0 RZ  // RZ = 160 is already set
        CALL _aes_add_round_key

        // Set the output ciphertext for the block
        POP2 RAB  // Retrieve the block output pointer from the stack below the state buffer
        MOV2 RCD RUV
        SET RT 16  // _aes_add_round_key counted RT down to 0
        CALL _memcpy_min1_max256

        // Deallocate the state buffer from the stack
        SET RT 16
        SFREE RT

        POP2 RYZ
        POP2 RWX
        POP2 RUV
        POPS RADDR
        RET


        .section data

my_key:
        .array 0x2b 0x7e 0x15 0x16 0x28 0xae 0xd2 0xa6 0xab 0xf7 0x15 0x88 0x09 0xcf 0x4f 0x3c
my_plaintext:
        .array 0x32 0x43 0xf6 0xa8 0x88 0x5a 0x30 0x8d 0x31 0x31 0x98 0xa2 0xe0 0x37 0x07 0x34
my_expected:
        .array 0x39 0x25 0x84 0x1d 0x02 0xdc 0x09 0xfb 0xdc 0x11 0x85 0x97 0x19 0x6a 0x0b 0x32


        .section text

main:
        PUSHS RADDR
        PUSH2 RUV
        PUSH2 RWX

        SET RA 16
        SALLOC RA
        RSR SADDR RUV
        SET RA 1
        ADD2 RUV RUV R0 RA

        SET RA 176
        SALLOC RA
        RSR SADDR RWX
        SET RA 1
        ADD2 RWX RWX R0 RA

        SET2 RAB my_key
        MOV2 RCD RWX
        CALL aes_key_expansion

        SET2 RAB my_plaintext
        MOV2 RCD RWX
        MOV2 REF RUV
        CALL aes_encrypt_block

        SET2 RAB my_expected
        MOV2 RCD RUV
        SET RT 16
        CALL _memcmp_min1_max256

        SET RA 176
        SFREE RA
        SET RA 16
        SFREE RA

        POP2 RWX
        POP2 RUV
        POPS RADDR
        RET
