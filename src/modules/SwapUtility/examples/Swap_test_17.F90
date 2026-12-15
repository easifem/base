!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Masked Swap when the sizes of a, b and mask differ

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE SwapUtility, ONLY: Swap
USE Test_Method, ONLY: OK

IMPLICIT NONE

! Test 1: b is the first part of a longer vector, so that an access past
! the end of b changes b(3)
BLOCK
  INTEGER(I4B) :: a(3), b(3)
  LOGICAL(LGT) :: mask(3)

  a = [1_I4B, 2_I4B, 3_I4B]
  b = [7_I4B, 8_I4B, 9_I4B]
  mask = .TRUE.
  CALL Swap(a, b(1:2), mask)
  CALL OK(ALL(a .EQ. [7_I4B, 8_I4B, 3_I4B]), "vector, short b: a")
  CALL OK(ALL(b(1:2) .EQ. [1_I4B, 2_I4B]), "vector, short b: b")
  CALL OK(b(3) .EQ. 9_I4B, "vector, short b: entry after b")
END BLOCK

! Test 2: a short mask, the entries after it do not change
BLOCK
  REAL(DFP) :: a(3), b(3)
  LOGICAL(LGT) :: mask(3)

  a = [1.0_DFP, 2.0_DFP, 3.0_DFP]
  b = [7.0_DFP, 8.0_DFP, 9.0_DFP]
  mask = [.FALSE., .TRUE., .TRUE.]
  CALL Swap(a, b, mask(1:2))
  CALL OK(ALL(a .EQ. [1.0_DFP, 8.0_DFP, 3.0_DFP]), "vector, short mask: a")
  CALL OK(ALL(b .EQ. [7.0_DFP, 2.0_DFP, 9.0_DFP]), "vector, short mask: b")
END BLOCK

! Test 3: matrices, the common block of a(3, 3), b(2, 3) and mask(3, 2)
! is (2, 2)
BLOCK
  REAL(DFP) :: a(3, 3), b(3, 3)
  LOGICAL(LGT) :: mask(3, 3)

  a = 1.0_DFP
  b = 2.0_DFP
  mask = .TRUE.
  mask(2, 1) = .FALSE.
  CALL Swap(a, b(1:2, :), mask(:, 1:2))
  CALL OK(ALL(a(1, 1:2) .EQ. 2.0_DFP) .AND. a(2, 2) .EQ. 2.0_DFP, &
          "matrix: a where mask is true")
  CALL OK(ALL(b(1, 1:2) .EQ. 1.0_DFP) .AND. b(2, 2) .EQ. 1.0_DFP, &
          "matrix: b where mask is true")
  CALL OK(a(2, 1) .EQ. 1.0_DFP .AND. b(2, 1) .EQ. 2.0_DFP, &
          "matrix: mask is false")
  CALL OK(ALL(a(3, :) .EQ. 1.0_DFP) .AND. ALL(a(:, 3) .EQ. 1.0_DFP), &
          "matrix: a outside the common block")
  CALL OK(ALL(b(3, :) .EQ. 2.0_DFP) .AND. ALL(b(:, 3) .EQ. 2.0_DFP), &
          "matrix: b outside the common block")
END BLOCK

END PROGRAM main
