        .section vectors

        .array 0x00 0x00
        .array 0x00 0x00
        .array 0x00 0x00
        .array 0x00 0x00
        .addr  Interrupt_Handler
        .addr  Syscall_Handler
        .addr  Fault_Handler
        .addr  Reset_Handler
