        .section text

Interrupt_Handler:
        RETI


Syscall_Handler:
        RETS


Fault_Handler:
        RSR CAUSE R0 RT
        HALT RT


Reset_Handler:
        SET2 RAB 0x01FF
        WSR SADDR RAB

        CALL main
        HALT RT
