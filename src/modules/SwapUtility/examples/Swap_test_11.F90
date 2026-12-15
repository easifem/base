!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Swap with empty arrays, array sections and full masks

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE SwapUtility, ONLY: Swap
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

! Test 1: empty vectors are allowed
BLOCK
  INTEGER(I4B) :: ia(0), ib(0), ic(2)
  CALL Swap(ia, ib)
  CALL OK(SIZE(ia) .EQ. 0 .AND. SIZE(ib) .EQ. 0, "empty vectors")

  ! only one vector is empty: nothing is exchanged
  ic = [1_I4B, 2_I4B]
  CALL Swap(ic, ib)
  CALL OK(ALL(ic .EQ. [1_I4B, 2_I4B]), "one empty vector")
END BLOCK

! Test 2: swap two rows of a matrix
BLOCK
  REAL(DFP) :: mat(3, 2)
  mat(1, :) = [1.0_DFP, 2.0_DFP]
  mat(2, :) = [3.0_DFP, 4.0_DFP]
  mat(3, :) = [5.0_DFP, 6.0_DFP]
  CALL Swap(mat(1, :), mat(3, :))
  CALL OK(ALL(ABS(mat(1, :) - [5.0_DFP, 6.0_DFP]) .LT. tol), "row 1")
  CALL OK(ALL(ABS(mat(2, :) - [3.0_DFP, 4.0_DFP]) .LT. tol), "row 2")
  CALL OK(ALL(ABS(mat(3, :) - [1.0_DFP, 2.0_DFP]) .LT. tol), "row 3")
END BLOCK

! Test 3: swap a section with stride 2 and a reversed vector
BLOCK
  INTEGER(I4B) :: ia(5), ib(3)
  ia = [1_I4B, 2_I4B, 3_I4B, 4_I4B, 5_I4B]
  ib = [10_I4B, 20_I4B, 30_I4B]
  CALL Swap(ia(1:5:2), ib(3:1:-1))
  CALL OK(ALL(ia .EQ. [30_I4B, 2_I4B, 20_I4B, 4_I4B, 10_I4B]), &
          "stride: a")
  CALL OK(ALL(ib .EQ. [5_I4B, 3_I4B, 1_I4B]), "stride: b")
END BLOCK

! Test 4: swap two blocks of one matrix
BLOCK
  INTEGER(I4B) :: mat(2, 4), mat0(2, 4)
  mat0 = RESHAPE([1_I4B, 2_I4B, 3_I4B, 4_I4B, &
                  5_I4B, 6_I4B, 7_I4B, 8_I4B], [2, 4])
  mat = mat0
  CALL Swap(mat(:, 1:2), mat(:, 3:4))
  CALL OK(ALL(mat(:, 1:2) .EQ. mat0(:, 3:4)), "block: left")
  CALL OK(ALL(mat(:, 3:4) .EQ. mat0(:, 1:2)), "block: right")
END BLOCK

! Test 5: a mask which is true everywhere gives a plain swap
BLOCK
  REAL(DFP) :: a(3), b(3), a2(2, 2), b2(2, 2)
  LOGICAL(LGT) :: mask(3), mask2(2, 2)
  a = [1.0_DFP, 2.0_DFP, 3.0_DFP]
  b = -a
  mask = .TRUE.
  CALL Swap(a, b, mask)
  CALL OK(ALL(ABS(a + [1.0_DFP, 2.0_DFP, 3.0_DFP]) .LT. tol), &
          "vector, mask true: a")
  CALL OK(ALL(ABS(b - [1.0_DFP, 2.0_DFP, 3.0_DFP]) .LT. tol), &
          "vector, mask true: b")

  a2 = 1.0_DFP
  b2 = 2.0_DFP
  mask2 = .TRUE.
  CALL Swap(a2, b2, mask2)
  CALL OK(ALL(ABS(a2 - 2.0_DFP) .LT. tol), "matrix, mask true: a")
  CALL OK(ALL(ABS(b2 - 1.0_DFP) .LT. tol), "matrix, mask true: b")

  ! a mask which is false everywhere changes nothing
  mask2 = .FALSE.
  CALL Swap(a2, b2, mask2)
  CALL OK(ALL(ABS(a2 - 2.0_DFP) .LT. tol), "matrix, mask false: a")
  CALL OK(ALL(ABS(b2 - 1.0_DFP) .LT. tol), "matrix, mask false: b")
END BLOCK

END PROGRAM main
