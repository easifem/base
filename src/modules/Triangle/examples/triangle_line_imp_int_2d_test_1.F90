!> author: Vikas Sharma, Ph. D.
! date: 2026-12-10
! summary: Testing triangle_line_imp_int_2d

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE Triangle_Method, ONLY: triangle_line_imp_int_2d
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP) :: t(2, 3), pint(2, 3)
INTEGER(I4B) :: n

t(:, 1) = [0.0_DFP, 0.0_DFP]
t(:, 2) = [2.0_DFP, 0.0_DFP]
t(:, 3) = [0.0_DFP, 1.0_DFP]

! Test 1: the line x = 0.5 meets edges 1 and 2 at non-integer points
BLOCK
  REAL(DFP) :: expected(2, 2)

  expected(:, 1) = [0.5_DFP, 0.0_DFP]
  expected(:, 2) = [0.5_DFP, 0.75_DFP]
  CALL triangle_line_imp_int_2d(t=t, a=1.0_DFP, b=0.0_DFP, c=-0.5_DFP, &
                                int_num=n, pint=pint)
  CALL OK(n .EQ. 2, "x = 0.5: two points")
  CALL OK(MAXVAL(ABS(pint(:, 1:2) - expected)) .LT. tol, &
          "x = 0.5: coordinates")
END BLOCK

! Test 2: the line x = 3 misses the triangle
BLOCK
  CALL triangle_line_imp_int_2d(t=t, a=1.0_DFP, b=0.0_DFP, c=-3.0_DFP, &
                                int_num=n, pint=pint)
  CALL OK(n .EQ. 0, "x = 3: no points")
END BLOCK

END PROGRAM main
