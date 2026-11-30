#macro SIZE 16 #endm

        .section data

_bubblesort_array:
        .space SIZE


        .section text

        /*
        * bubblesort(p RAB, u RC) -> void
        *
        * Sorts an array of signed 8-bit values whose base address is RAB and whose size is RC
        * in place.
        */
bubblesort:
        CMP RC R0
        JMPI NOT_EQUAL _bubblesort_start
        RET
_bubblesort_start:
        PUSH2 RUV
        PUSH2 RWX

        SET RD 1

        // Outer loop initialization
        SUB RE RC RD
_bubblesort_outer_loop:

        // Inner loop initialization
        SUB RF RC RD
_bubblesort_inner_loop:
        // Load arr[RF] and arr[RF + 1]
        ADD2 RUV RAB R0 RF
        LD RW RU +0
        LD RX RU +1

        CMP RX RW
        JMPI GREATER_EQUAL _bubblesort_swap_end
_bubblesort_swap:
        ST RW RU +1
        ST RX RU +0
_bubblesort_swap_end:

        // Inner loop maintenance
        SUB RF RF RD
        CMP RF R0
        JMPI NOT_EQUAL _bubblesort_inner_loop
_bubblesort_inner_loop_end:

        // Outer loop maintenance
        SUB RE RE RD
        CMP RE R0
        JMPI NOT_EQUAL _bubblesort_outer_loop
_bubblesort_outer_loop_end:

        POP2 RWX
        POP2 RUV
        RET


main:
        PUSHS RADDR

        // random_seed(0x02, 0x00, 0x00)
        SET RA 0x02
        SET RB 0x00
        SET RC 0x00
        CALL random_seed

        // random_array(_bubblesort_array, SIZE)
        SET2 RAB _bubblesort_array
        SET RC SIZE
        CALL random_array

        // bubblesort(_bubblesort_array, SIZE)
        SET2 RAB _bubblesort_array
        SET RC SIZE
        CALL bubblesort

        // return 0
        SET RT 0
        POPS RADDR
        RET
