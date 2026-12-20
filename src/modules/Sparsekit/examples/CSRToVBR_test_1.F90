!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Convert a CSR matrix to variable block row format

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: CSRToVBR
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP) :: a(7), b(9)
INTEGER(I4B) :: ja(7), ia(4), nr, nc, kvstr(4), kvstc(4), ib(4), jb(3), &
  kb(4), iwk(6), ierr

! The matrix in the tests is
!   | 1 2 5 |
!   | 3 4 6 |
!   | 0 0 7 |
a = [1.0_DFP, 2.0_DFP, 5.0_DFP, 3.0_DFP, 4.0_DFP, 6.0_DFP, 7.0_DFP]
ja = [1, 2, 3, 1, 2, 3, 3]
ia = [1, 4, 7, 8]

! Test 1: job = 1 finds the blocks. Rows 1 and 2 form the first block row.
! Columns 1 and 2 form the first block column.
CALL CSRToVBR(3, ia, ja, a, nr, nc, kvstr, kvstc, ib, jb, kb, b, 1, iwk, &
              4, 9, ierr)
CALL OK(ierr .EQ. 0, "success")
CALL OK(nr .EQ. 2 .AND. nc .EQ. 2, "number of block rows and columns")
CALL OK(ALL(kvstr(1:3) .EQ. [1, 3, 4]), &
        "first row of each block row")
CALL OK(ALL(kvstc(1:3) .EQ. [1, 3, 4]), &
        "first column of each block column")
CALL OK(ALL(ib(1:3) .EQ. [1, 3, 4]), &
        "block row starts")
CALL OK(ALL(jb(1:3) .EQ. [1, 2, 2]), &
        "block column indices")
CALL OK(ALL(kb(1:4) .EQ. [1, 5, 7, 8]), &
        "start of each block")
CALL OK(ALL(ABS(b(1:7) - &
            [1.0_DFP, 3.0_DFP, 2.0_DFP, 4.0_DFP, 5.0_DFP, 6.0_DFP, &
              7.0_DFP]) .LT. tol), &
        "values, block by block")

! Test 2: job = 0 uses the blocks of the caller. Here all columns form one
! block column, so the block of row 3 also stores two zeros.
nr = 2
nc = 1
kvstr(1:3) = [1, 3, 4]
kvstc(1:2) = [1, 4]
CALL CSRToVBR(3, ia, ja, a, nr, nc, kvstr, kvstc, ib, jb, kb, b, 0, iwk, &
              4, 9, ierr)
CALL OK(ierr .EQ. 0, "given blocks: success")
CALL OK(ALL(ib(1:3) .EQ. [1, 2, 3]), &
        "given blocks: block row starts")
CALL OK(ALL(jb(1:2) .EQ. [1, 1]), &
        "given blocks: block column indices")
CALL OK(ALL(kb(1:3) .EQ. [1, 7, 10]), &
        "given blocks: start of each block")
CALL OK(ALL(ABS(b - &
            [1.0_DFP, 3.0_DFP, 2.0_DFP, 4.0_DFP, 5.0_DFP, 6.0_DFP, 0.0_DFP, &
              0.0_DFP, 7.0_DFP]) .LT. tol), &
        "given blocks: values")

END PROGRAM main
