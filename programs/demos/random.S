        /*
        * An implementation of Daniel Dunn's XABC PRG for generating random bytes and bytestreams.
        */


        .section data

_random_a:
        .space 1
_random_b:
        .space 1
_random_c:
        .space 1
_random_x:
        .space 1


        .section text

        /*
        * random_seed(u RA, u RB, u RC) -> void
        *
        * Seed the initial global state of the random library with the 8-bit values in RA, RB, RC.
        */
random_seed:
        SET2 REF _random_a
        ST RA RE +0  // _random_a = RA
        ST RB RE +1  // _random_b = RB
        ST RC RE +2  // _random_c = RC
        ST R0 RE +3  // _random_x = 00
        RET


        /*
        * random_rand8(void) -> u RT
        *
        * Generate a random 8-bit value and return it through RT.
        */
random_rand8:
        SET2 REF _random_a

        // RD = _random_x++
        LD RD RE +3
        SET RA 1
        ADD RD RD RA
        ST RD RE +3

        // RA, RB, RC = _random_a, _random_b, _random_c
        LD RA RE +0
        LD RB RE +1
        LD RC RE +2

        // _random_a = (_random_a ^ _random_c) ^ _random_x
        XOR RA RA RC
        XOR RA RA RD
        ST RA RE +0

        // _random_b = _random_b + _random_a
        ADD RB RB RA
        ST RB RE +1

        // _random_c = (_random_c + ((_random_b >> 1) | (_random_b << 7))) ^ _random_a
        RRC R0 RB
        RRC RB RB
        ADD RC RC RB
        XOR RC RC RA
        ST RC RE +2

        // return _random_c
        MOV RT RC
        RET


        /*
        * random_array(p RAB, u RC) -> void
        *
        * Fill the array whose base address is RAB and whose size is RC with random bytes.
        */
random_array:
        // If the length of the array is zero, return without doing anything
        CMP RC R0
        JMPI EQUAL _random_array_exit

        // Prologue
        PUSHS RADDR
        PUSH2 RUV
        PUSH2 RWX
        PUSH2 RYZ

        // Local reassignment
        MOV2 RUV RAB
        MOV RW RC
        SET RX 1

        // At this point, RW is known to be non-zero, so we do { ... } while (RW > 0)
        SET2 RYZ _random_array_loop
_random_array_loop:
        CALL random_rand8
        ST RT RU +0
        ADD2 RUV RUV R0 RX

        SUB RW RW RX
        CMP R0 RW
        JMP BELOW RYZ  // Avoid the extra SET2 that JMPI would add on each iteration
_random_array_loop_end:

        // Epilogue
        POP2 RYZ
        POP2 RWX
        POP2 RUV
        POPS RADDR
_random_array_exit:
        RET
