!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Convert a skyline matrix to symmetric sparse row format

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: SSKToSSR
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP) :: asky(6), ao(6)
INTEGER(I4B) :: isky(4), jao(6), iao(4), ierr

! The lower triangle of the matrix is
!   | 2     |
!   | 1 4   |
!   | 3 0 5 |
asky = [2.0_DFP, 1.0_DFP, 4.0_DFP, 3.0_DFP, 0.0_DFP, 5.0_DFP]

! Test 1: imod = 1, so `isky` holds the start of each row
isky = [1, 2, 4, 7]
CALL SSKToSSR(3, 1, asky, isky, ao, jao, iao, 6, ierr)
CALL OK(ierr .EQ. 0, "success")
! The routine drops the zero in row 3
CALL OK(ALL(iao .EQ. [1, 2, 4, 6]), &
        "row starts")
CALL OK(ALL(ABS(ao(1:5) - &
            [2.0_DFP, 1.0_DFP, 4.0_DFP, 3.0_DFP, 5.0_DFP]) .LT. tol), &
        "values")
CALL OK(ALL(jao(1:5) .EQ. [1, 1, 2, 1, 3]), &
        "column indices")

! Test 2: `imod` must be 0, 1 or 2
CALL SSKToSSR(3, 3, asky, isky, ao, jao, iao, 6, ierr)
CALL OK(ierr .EQ. -1, "wrong imod")

END PROGRAM main
