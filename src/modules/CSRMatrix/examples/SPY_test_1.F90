!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: Write the sparsity pattern of a CSR matrix for gnuplot
!
! Description:
!   SPY with ext = "gp" writes two files: `<filename>.txt` with one
!   line "column row value" for each stored entry, and the gnuplot
!   script `<filename>.gp`. The test reads the data file back and
!   checks each entry, and checks that the script has a plot command.
!   The other formats (pdf, svg, png, eps, ps) need PLPLOT and are
!   not tested here.
!
!   The matrix is
!
!   | 1 0 2 |
!   | 0 3 0 |
!   | 4 0 5 |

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

CHARACTER(*), PARAMETER :: fname = "SPY_test_1"
REAL(DFP), PARAMETER :: tol = 1.0E-5_DFP
INTEGER(I4B), PARAMETER :: IA(4) = [1, 3, 4, 6]
INTEGER(I4B), PARAMETER :: JA(5) = [1, 3, 2, 1, 3]
INTEGER(I4B), PARAMETER :: rows(5) = [1, 1, 2, 3, 3]
REAL(DFP), PARAMETER :: A(5) = [1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP, &
                                5.0_DFP]
TYPE(CSRMatrix_) :: mat

CALL Initiate(obj=mat, A=A, IA=IA, JA=JA)

CALL SPY(obj=mat, filename=fname, ext="gp")

! Test 1: both files are written
BLOCK
  LOGICAL(LGT) :: isTxt, isGp

  INQUIRE (FILE=fname//".txt", EXIST=isTxt)
  INQUIRE (FILE=fname//".gp", EXIST=isGp)
  CALL OK(isTxt, "gp: data file is written")
  CALL OK(isGp, "gp: script file is written")
END BLOCK

! Test 2: the data file has one line "column row value" per entry
BLOCK
  INTEGER(I4B) :: cols(10), rws(10), n
  REAL(DFP) :: vals(10)

  CALL ReadData(fname//".txt", cols, rws, vals, n)

  CALL OK(n .EQ. SIZE(A), "gp: one data line per entry")
  IF (n .EQ. SIZE(A)) THEN
    CALL OK(ALL(cols(1:n) .EQ. JA), "gp: column of each entry")
    CALL OK(ALL(rws(1:n) .EQ. rows), "gp: row of each entry")
    CALL OK(MAXVAL(ABS(vals(1:n) - A)) .LT. tol, &
            "gp: value of each entry")
  END IF
END BLOCK

! Test 3: the script plots the data file
BLOCK
  CALL OK(HasLine(fname//".gp", "plot'"//fname//".txt'"), &
          "gp: script plots the data file")
END BLOCK

CALL DEALLOCATE(mat)

CONTAINS

! Read the data lines "column row value" of the file, skip the
! header lines (they start with #), then delete the file
SUBROUTINE ReadData(fileName, cols, rws, vals, n)
  CHARACTER(*), INTENT(IN) :: fileName
  INTEGER(I4B), INTENT(OUT) :: cols(:)
  INTEGER(I4B), INTENT(OUT) :: rws(:)
  REAL(DFP), INTENT(OUT) :: vals(:)
  INTEGER(I4B), INTENT(OUT) :: n

  INTEGER(I4B) :: unitNo, iostat
  CHARACTER(256) :: aline, iomsg

  OPEN (NEWUNIT=unitNo, FILE=fileName, STATUS="OLD", ACTION="READ")
  n = 0
  readLoop: DO
    READ (unitNo, "(A)", IOSTAT=iostat, IOMSG=iomsg) aline
    IF (iostat .NE. 0) EXIT readLoop
    IF (INDEX(aline, "#") .GT. 0) CYCLE readLoop
    IF (LEN_TRIM(aline) .EQ. 0) CYCLE readLoop
    n = n + 1
    IF (n .GT. SIZE(cols)) EXIT readLoop
    READ (aline, *) cols(n), rws(n), vals(n)
  END DO readLoop
  CLOSE (unitNo, STATUS="DELETE")
END SUBROUTINE ReadData

! True if a line of the file contains text, then delete the file
FUNCTION HasLine(fileName, text) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: fileName
  CHARACTER(*), INTENT(IN) :: text
  LOGICAL(LGT) :: ans

  INTEGER(I4B) :: unitNo, iostat
  CHARACTER(256) :: aline, iomsg

  OPEN (NEWUNIT=unitNo, FILE=fileName, STATUS="OLD", ACTION="READ")
  ans = .FALSE.
  readLoop: DO
    READ (unitNo, "(A)", IOSTAT=iostat, IOMSG=iomsg) aline
    IF (iostat .NE. 0) EXIT readLoop
    IF (INDEX(aline, text) .GT. 0) ans = .TRUE.
  END DO readLoop
  CLOSE (unitNo, STATUS="DELETE")
END FUNCTION HasLine

END PROGRAM main
