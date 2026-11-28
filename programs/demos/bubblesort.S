#macro SIZE 16 #endm

        .section data

_bubblesort_array:
        .space SIZE


        .section text

        /*
        * bubblesort(p RAB, u RC) -> void
        *
        * Sorts an array whose base address is RAB and whose size is RC in place.
        */
bubblesort:
        RET


main:
        PUSHS RADDR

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
