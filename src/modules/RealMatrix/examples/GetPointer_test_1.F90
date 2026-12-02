!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing GetPointer of RealMatrix_

PROGRAM main
USE BaseType, ONLY: RealMatrix_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE RealMatrix_Method, ONLY: GetPointer
USE RealMatrix_Method, ONLY: Initiate
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(RealMatrix_), TARGET :: obj
REAL(DFP), POINTER :: ptr(:, :)

CALL Initiate(obj, [2_I4B, 2_I4B])
ptr => GetPointer(obj, 1.0_DFP)

! Test 1: the pointer is associated with the data of obj
BLOCK
  CALL OK(ASSOCIATED(ptr, obj%val), "GetPointer: points to obj%val")
END BLOCK

! Test 2: writing through the pointer changes obj
BLOCK
  ptr(2, 1) = 7.0_DFP
  CALL OK(obj%val(2, 1) .EQ. 7.0_DFP, "GetPointer: write through")
END BLOCK

NULLIFY (ptr)
END PROGRAM main
