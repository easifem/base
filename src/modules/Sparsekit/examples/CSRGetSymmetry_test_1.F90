!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Measure the symmetry of a CSR matrix

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: CSRGetSymmetry
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP) :: a(4), ao(4), av, fas, fan
INTEGER(I4B) :: ja(4), ia(3), jao(4), iao(3), imatch

! Test 1: the pattern is symmetric
!   | 1 3 | = | 1 2 | + |  0 1 |
!   | 1 2 |   | 2 2 |   | -1 0 |
a = [1.0_DFP, 3.0_DFP, 1.0_DFP, 2.0_DFP]
ja = [1, 2, 1, 2]
ia = [1, 3, 5]
CALL CSRGetSymmetry(2, .FALSE., a, ja, ia, ao, jao, iao, imatch, av, fas, fan)
CALL OK(imatch .EQ. 4 .AND. ABS(av - 1.0_DFP) .LT. tol, "matching elements")
CALL OK(ABS(fas - SQRT(13.0_DFP)) .LT. tol, "norm of the symmetric part")
CALL OK(ABS(fan - SQRT(2.0_DFP)) .LT. tol, "norm of the nonsymmetric part")
CALL OK(ALL(ABS(ao - [1.0_DFP, 1.0_DFP, 3.0_DFP, 2.0_DFP]) .LT. tol), &
        "transposed matrix")

! Test 2: the element 2 has no matching element
!   | 1 2 | = | 1 1 | + |  0 1 |
!   | 0 3 |   | 1 3 |   | -1 0 |
a(1:3) = [1.0_DFP, 2.0_DFP, 3.0_DFP]
ja(1:3) = [1, 2, 2]
ia = [1, 3, 4]
CALL CSRGetSymmetry(2, .FALSE., a, ja, ia, ao, jao, iao, imatch, av, fas, fan)
CALL OK(imatch .EQ. 2, "no match: matching elements")
CALL OK(ABS(av - 2.0_DFP/3.0_DFP) .LT. tol, "no match: relative number")
CALL OK(ABS(fas - SQRT(12.0_DFP)) .LT. tol, "no match: symmetric part")
CALL OK(ABS(fan - SQRT(2.0_DFP)) .LT. tol, "no match: nonsymmetric part")

! Test 3: the same arrays are the upper triangle of a symmetric matrix
!   | 1 2 |
!   | 2 3 |
CALL CSRGetSymmetry(2, .TRUE., a, ja, ia, ao, jao, iao, imatch, av, fas, fan)
CALL OK(imatch .EQ. 3 .AND. ABS(av - 1.0_DFP) .LT. tol, "symmetric: matches")
CALL OK(ABS(fas - SQRT(18.0_DFP)) .LT. tol, "symmetric: symmetric part")
CALL OK(ABS(fan) .LT. tol, "symmetric: nonsymmetric part")

END PROGRAM main
