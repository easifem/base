!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Solve a system with the LU factors

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: LUSolve
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
! The complete LU factors of
!   A = | 2 1 1 |
!       | 4 4 0 |
!       | 2 0 5 |
! are
!   L = | 1    0  0 |   U = | 2 1  1 |
!       | 2    1  0 |       | 0 2 -2 |
!       | 1 -1/2  1 |       | 0 0  3 |
REAL(DFP) :: alu(10), x(3)
INTEGER(I4B) :: jlu(10), ju(3)

! Elements 1 to 3 of alu are the inverses of the diagonal of U.
! Element 4 is not used. The other elements are the rows of L and U.
alu = [2.0_DFP, 2.0_DFP, 3.0_DFP, 1.0_DFP, 1.0_DFP, 1.0_DFP, 2.0_DFP, &
  -2.0_DFP, 1.0_DFP, -0.5_DFP]
alu(1:3) = 1.0_DFP/alu(1:3)
jlu = [5, 7, 9, 11, 2, 3, 1, 3, 1, 2]
ju = [5, 8, 11]

! Test 1: A*x = (7, 12, 17)
CALL LUSolve(3, [7.0_DFP, 12.0_DFP, 17.0_DFP], x, alu, jlu, ju)
CALL OK(ALL(ABS(x - [1.0_DFP, 2.0_DFP, 3.0_DFP]) .LT. tol), &
        "solution")

! Test 2: A*x = (4, 8, 7)
CALL LUSolve(3, [4.0_DFP, 8.0_DFP, 7.0_DFP], x, alu, jlu, ju)
CALL OK(ALL(ABS(x - [1.0_DFP, 1.0_DFP, 1.0_DFP]) .LT. tol), &
        "another right-hand side")

END PROGRAM main
