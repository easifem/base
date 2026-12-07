!> author: Vikas Sharma, Ph.D.
! date: 2026-12-07
! summary: line_exp2imp_2d gives the unit normal form and zeros
! for a degenerate line.

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: LGT
USE Line_Method, ONLY: line_exp2imp_2d
USE Line_Method, ONLY: line_imp_is_degenerate_2d
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP) :: p1(2), p2(2), x(2)
REAL(DFP) :: a, b, c
LOGICAL(LGT) :: isok

! vertical line x = 1: a = 1, b = 0, c = -1
p1 = [1.0_DFP, 0.0_DFP]
p2 = [1.0_DFP, 2.0_DFP]
CALL line_exp2imp_2d(p1, p2, a, b, c)
isok = ABS(a - 1.0_DFP) < tol .AND. ABS(b) < tol &
       .AND. ABS(c + 1.0_DFP) < tol
CALL OK(isok, "vertical line: a = 1, b = 0, c = -1")

! a*x + b*y + c is the distance of (4, 5) from x = 1
x = [4.0_DFP, 5.0_DFP]
isok = ABS(a * x(1) + b * x(2) + c - 3.0_DFP) < tol
CALL OK(isok, "vertical line: signed distance of (4, 5) is 3")

! slanted line through (0, 0) and (3, 4): a = 0.8, b = -0.6, c = 0
p1 = [0.0_DFP, 0.0_DFP]
p2 = [3.0_DFP, 4.0_DFP]
CALL line_exp2imp_2d(p1, p2, a, b, c)
isok = ABS(a - 0.8_DFP) < tol .AND. ABS(b + 0.6_DFP) < tol &
       .AND. ABS(c) < tol
CALL OK(isok, "slanted line: a = 0.8, b = -0.6, c = 0")

! large coordinates: (a, b) is still a unit vector
p1 = [1.0E+8_DFP, 2.0E+8_DFP]
p2 = [3.0E+8_DFP, 5.0E+8_DFP]
CALL line_exp2imp_2d(p1, p2, a, b, c)
isok = ABS(a * a + b * b - 1.0_DFP) < tol
CALL OK(isok, "large coordinates: a**2 + b**2 = 1")

! degenerate line: the outputs are set to zero
a = 99.0_DFP
b = 99.0_DFP
c = 99.0_DFP
p1 = [1.0_DFP, 1.0_DFP]
p2 = [1.0_DFP, 1.0_DFP]
CALL line_exp2imp_2d(p1, p2, a, b, c)
isok = a == 0.0_DFP .AND. b == 0.0_DFP .AND. c == 0.0_DFP
CALL OK(isok, "degenerate line: a = b = c = 0")

isok = line_imp_is_degenerate_2d(a, b, c)
CALL OK(isok, "degenerate line: line_imp_is_degenerate_2d is true")

END PROGRAM main
