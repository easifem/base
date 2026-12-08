!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Testing the RealVector_Pointer function
!
! RealVector_Pointer returns a pointer to a new RealVector_. The caller
! owns the target and must deallocate it.

PROGRAM main
USE BaseType, ONLY: RealVector_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE RealVector_Method, ONLY: RealVector_Pointer
USE RealVector_Method, ONLY: Size
USE Test_Method, ONLY: OK
IMPLICIT NONE

CLASS(RealVector_), POINTER :: obj

! Test 1: RealVector_Pointer(tSize) gives a zero vector of size tSize
BLOCK
  obj => RealVector_Pointer(4_I4B)
  CALL OK(ASSOCIATED(obj), "RealVector_Pointer(tSize): associated")
  CALL OK(Size(obj) .EQ. 4, "RealVector_Pointer(tSize): Size")
  CALL OK(ALL(obj%val .EQ. 0.0_DFP), &
          "RealVector_Pointer(tSize): values are zero")
  DEALLOCATE (obj)
END BLOCK

! Test 2: RealVector_Pointer(val) copies an integer vector
BLOCK
  obj => RealVector_Pointer([1_I4B, -2_I4B, 3_I4B])
  CALL OK(Size(obj) .EQ. 3, "RealVector_Pointer(int val): Size")
  CALL OK(ALL(obj%val .EQ. [1.0_DFP, -2.0_DFP, 3.0_DFP]), &
          "RealVector_Pointer(int val): values")
  DEALLOCATE (obj)
END BLOCK

! Test 3: RealVector_Pointer(val) copies a real vector
BLOCK
  obj => RealVector_Pointer([0.5_DFP, 1.5_DFP])
  CALL OK(Size(obj) .EQ. 2, "RealVector_Pointer(real val): Size")
  CALL OK(ALL(obj%val .EQ. [0.5_DFP, 1.5_DFP]), &
          "RealVector_Pointer(real val): values")
  DEALLOCATE (obj)
END BLOCK

END PROGRAM main
