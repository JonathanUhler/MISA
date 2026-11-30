        /*
void merge(int arr[], int left, int mid, int right) {
    int n1 = mid - left + 1;
    int n2 = right - mid;

    int L[n1], R[n2];

    for (int i = 0; i < n1; i++)
        L[i] = arr[left + i];

    for (int j = 0; j < n2; j++)
        R[j] = arr[mid + 1 + j];

    int i = 0, j = 0, k = left;

    while (i < n1 && j < n2) {
        if (L[i] <= R[j])
            arr[k++] = L[i++];
        else
            arr[k++] = R[j++];
    }

    while (i < n1)
        arr[k++] = L[i++];

    while (j < n2)
        arr[k++] = R[j++];
}        */


        #macro SIZE 16 #endm

        .section data

_mergesort_array:
        .space SIZE


        .section text

        /*
        * merge(p RAB, u RC, u RD, u RE) -> void
        */
merge:
        PUSH2 RUV
        PUSH2 RWX
        PUSH2 RYZ

        

        POP2 RYZ
        POP2 RWX
        POP2 RUV
        RET


        /*
        * mergesort(p RAB, u RC, u RD) -> void
        *
        * Run mergesort on the slice [RC : RD] of the array of 8-bit signed values whose base
        * address is RAB.
        */
mergesort:
        CMP RC RD
        JMPI BELOW _mergesort_recurse
        RET

_mergesort_recurse:
        PUSHS RADDR
        PUSH2 RUV
        PUSH RX
        PUSH RY
        PUSH RZ

        MOV2 RUV RAB
        MOV RX RC
        MOV RZ RD

        // mid = left + (right - left) / 2
        SUB RY RX RZ
        CLR
        RRC RY RY
        ADD RY RY RZ

        // mergesort(RUV, RX, RY)
        MOV RC RX
        MOV RD RY
        CALL mergesort

        // mergesort(RUV, RY + 1, RX)
        MOV2 RAB RUV
        SET RC 1
        ADD RC RY RC
        MOV RD RX
        CALL mergesort

        // merge(arr, left, mid, right)
        MOV2 RAB RUV
        MOV RC RX
        MOV RD RY
        MOV RE RZ
        CALL merge

        POP RZ
        POP RY
        POP RX
        POP2 RUV
        POPS RADDR
        RET


main:
        PUSHS RADDR

        // random_seed(0x03, 0x00, 0x00)
        SET RA 0x03
        SET RB 0x00
        SET RC 0x00
        CALL random_seed

        // random_array(_mergesort_array, SIZE)
        SET2 RAB _mergesort_array
        SET RC SIZE
        CALL random_array

        // mergesort(_mergesort_array, 0, SIZE - 1)
        SET2 RAB _mergesort_array
        SET RC 0
        SET RT 1
        SET RD SIZE
        SUB RD RD RT
        CALL mergesort

        // return 0
        SET RT 0
        POPS RADDR
        RET

