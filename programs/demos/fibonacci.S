#macro NUM 14 #endm

        .section data

_fibonacci_answer:
        .space 2


        .section text

        /*
        * fibonacci(u RT) -> RAB
        *
        * Compute the RT-th fibonacci number modulo 2**16 recursively and store the result in RAB.
        */
fibonacci:
        // if (n <= 1) return n
        SET RA 1
        CMP RA RT
        JMPI BELOW _fibonacci_recurse
        MOV2 RAB R0 RT
        RET

_fibonacci_recurse:
        PUSHS RADDR
        PUSH2 RUV
        PUSH2 RWX

        SUB RU RT RA
        SUB RV RU RA

        // fibonacci(n - 1)
        MOV RT RU
        CALL fibonacci
        MOV2 RWX RAB

        // + fibonacci(n - 2)
        MOV RT RV
        CALL fibonacci
        ADD2 RAB RAB RWX

        POP2 RWX
        POP2 RUV
        POPS RADDR
        RET


main:
        PUSHS RADDR

        // fibonacci(NUM)
        SET RT NUM
        CALL fibonacci

        SET2 REF _fibonacci_answer
        ST RA RE +0
        ST RB RE +1

        // return 0
        MOV RT RB
        POPS RADDR
        RET
