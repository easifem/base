!> author: Vikas Sharma, Ph. D.
! date: 2026-12-08
! summary: SPY with a matrix without values, mixed case ext and errors
!
! Description:
!   Regression test for easifem/base#978.
!
!   Test 1 writes a matrix whose values are not allocated with
!   ext = "Gp" (mixed case). The data file has one line per entry with
!   the value 1.
!   Test 2 uses an unknown ext. SPY prints an error and writes no file.
!   Test 3 uses a file name in a folder that does not exist. SPY prints
!   an error and returns; the program does not stop.
!
!   The pattern is
!
!   | x 0 x |
!   | 0 x 0 |
!   | x 0 x |

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: Initiate
USE CSRMatrix_Method, ONLY: SPY
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "SPY_test_2"
CHARACTER(*), PARAMETER :: badDir = "no_such_dir_SPY_test_2/"
REAL(DFP), PARAMETER :: tol = 1.0E-5_DFP
INTEGER(I4B), PARAMETER :: IA(4) = [1, 3, 4, 6]
INTEGER(I4B), PARAMETER :: JA(5) = [1, 3, 2, 1, 3]
INTEGER(I4B), PARAMETER :: rows(5) = [1, 1, 2, 3, 3]
REAL(DFP), PARAMETER :: A(5) = [1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP, &
                                5.0_DFP]
TYPE(CSRMatrix_) :: mat

CALL Initiate(obj=mat, A=A, IA=IA, JA=JA)
DEALLOCATE (mat%A)

! Test 1: no values, ext = "Gp", every value is written as 1
BLOCK
  INTEGER(I4B) :: cols(10), rws(10), n, ngp
  REAL(DFP) :: vals(10)

  CALL SPY(obj=mat, filename=fname, ext="Gp")

  CALL ReadData(fname//".txt", cols, rws, vals, n)
  CALL ReadData(fname//".gp", cols(6:), rws(6:), vals(6:), ngp)
  CALL OK(ngp .EQ. 0, "Gp: script file is written")
  CALL OK(n .EQ. SIZE(JA), "no values: one data line per entry")
  CALL OK(ALL(cols(1:5) .EQ. JA) .AND. ALL(rws(1:5) .EQ. rows), &
          "no values: column and row of each entry")
  CALL OK(ALL(ABS(vals(1:5) - 1.0_DFP) .LT. tol), &
          "no values: value 1 for each entry")
END BLOCK

! Test 2: unknown ext, no file is written
BLOCK
  LOGICAL(LGT) :: isFile

  CALL SPY(obj=mat, filename=fname, ext="xyz")
  INQUIRE (FILE=fname//".xyz", EXIST=isFile)
  CALL OK(.NOT. isFile, "unknown ext: no file is written")
END BLOCK

! Test 3: the file cannot be opened, SPY returns without STOP
BLOCK
  LOGICAL(LGT) :: isFile

  CALL SPY(obj=mat, filename=badDir//fname, ext="gp")
  INQUIRE (FILE=badDir//fname//".gp", EXIST=isFile)
  CALL OK(.NOT. isFile, "bad path: SPY returns, no file is written")
END BLOCK

CALL DEALLOCATE(mat)

CONTAINS

! Read the lines "column row value" of the file and delete the file.
! Lines that are not of this form (header, gnuplot commands) are
! skipped. n is the number of lines read, -1 if the file is missing.
! cols, rws and vals are zero after the last line read.
SUBROUTINE ReadData(fileName, cols, rws, vals, n)
  CHARACTER(*), INTENT(IN) :: fileName
  INTEGER(I4B), INTENT(OUT) :: cols(:)
  INTEGER(I4B), INTENT(OUT) :: rws(:)
  REAL(DFP), INTENT(OUT) :: vals(:)
  INTEGER(I4B), INTENT(OUT) :: n

  INTEGER(I4B) :: unitNo, iostat
  CHARACTER(256) :: aline, iomsg

  cols = 0
  rws = 0
  vals = 0.0_DFP
  n = -1
  OPEN (NEWUNIT=unitNo, FILE=fileName, STATUS="OLD", ACTION="READ", &
        IOSTAT=iostat, IOMSG=iomsg)
  IF (iostat .NE. 0) RETURN
  n = 0
  readLoop: DO
    READ (unitNo, "(A)", IOSTAT=iostat, IOMSG=iomsg) aline
    IF (iostat .NE. 0) EXIT readLoop
    READ (aline, *, IOSTAT=iostat, IOMSG=iomsg) cols(n + 1), &
      rws(n + 1), vals(n + 1)
    IF (iostat .EQ. 0) n = n + 1
  END DO readLoop
  CLOSE (unitNo, STATUS="DELETE")
END SUBROUTINE ReadData

END PROGRAM main
