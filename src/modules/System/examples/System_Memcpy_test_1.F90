!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing System_Memcpy

PROGRAM main
USE GlobalData, ONLY: DFP
USE ISO_C_BINDING, ONLY: C_INTPTR_T
USE ISO_C_BINDING, ONLY: C_LOC
USE ISO_C_BINDING, ONLY: C_SIZEOF
USE ISO_C_BINDING, ONLY: C_SIZE_T
USE SystemInterface, ONLY: System_Memcpy
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), TARGET :: src(3), dest(3)
INTEGER(C_INTPTR_T) :: srcAddr, destAddr

src = [1.0_DFP, 2.0_DFP, 3.0_DFP]
dest = 0.0_DFP
srcAddr = TRANSFER(C_LOC(src), srcAddr)
destAddr = TRANSFER(C_LOC(dest), destAddr)

! Test 1: n is the number of bytes
CALL System_Memcpy(destAddr, srcAddr, 2_C_SIZE_T * C_SIZEOF(src(1)))
CALL OK(ALL(dest .EQ. [1.0_DFP, 2.0_DFP, 0.0_DFP]), &
        "System_Memcpy: copies two values")

! Test 2: zero bytes changes nothing
CALL System_Memcpy(destAddr, srcAddr, 0_C_SIZE_T)
CALL OK(ALL(dest .EQ. [1.0_DFP, 2.0_DFP, 0.0_DFP]), &
        "System_Memcpy: zero bytes")
END PROGRAM main
