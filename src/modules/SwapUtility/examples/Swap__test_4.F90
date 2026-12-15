!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Swap_ writes only the leading block of a larger array

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE SwapUtility, ONLY: Swap_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

! Test 1: rank 3, a(k, i, j) = b(i, j, k)
BLOCK
  REAL(DFP) :: b(2, 3, 4), a(5, 5, 5)
  INTEGER(I4B) :: ii
  b = RESHAPE([(REAL(ii, DFP), ii=1, 24)], [2, 3, 4])
  a = -1.0_DFP
  CALL Swap_(a, b, 3, 1, 2)
  CALL OK(ABS(a(4, 1, 2) - b(1, 2, 4)) .LT. tol, "rank 3: a(4,1,2)")
  CALL OK(ABS(a(3, 2, 3) - b(2, 3, 3)) .LT. tol, "rank 3: a(3,2,3)")
  CALL OK(ABS(SUM(a(1:4, 1:2, 1:3)) - SUM(b)) .LT. tol, &
          "rank 3: leading block")
  CALL OK(COUNT(ABS(a + 1.0_DFP) .LT. tol) .EQ. SIZE(a) - SIZE(b), &
          "rank 3: other entries are not changed")
END BLOCK

! Test 2: rank 4, a(i, k, j, l) = b(i, j, k, l)
BLOCK
  REAL(DFP) :: b(2, 3, 4, 5), a(5, 5, 5, 5)
  INTEGER(I4B) :: ii
  b = RESHAPE([(REAL(ii, DFP), ii=1, 120)], [2, 3, 4, 5])
  a = -1.0_DFP
  CALL Swap_(a, b, 1, 3, 2, 4)
  CALL OK(ABS(a(2, 4, 1, 5) - b(2, 1, 4, 5)) .LT. tol, &
          "rank 4: a(2,4,1,5)")
  CALL OK(ABS(SUM(a(1:2, 1:4, 1:3, 1:5)) - SUM(b)) .LT. tol, &
          "rank 4: leading block")
  CALL OK(COUNT(ABS(a + 1.0_DFP) .LT. tol) .EQ. SIZE(a) - SIZE(b), &
          "rank 4: other entries are not changed")
END BLOCK

! Test 3: an empty b changes nothing
BLOCK
  REAL(DFP) :: b(0, 3), a(4, 4)
  a = -1.0_DFP
  CALL Swap_(a, b, 2, 1)
  CALL OK(ALL(ABS(a + 1.0_DFP) .LT. tol), "empty b")
END BLOCK

END PROGRAM main
