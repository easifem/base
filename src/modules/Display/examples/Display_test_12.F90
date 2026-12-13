!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Shortened matrices are aligned; entries are colored by value

PROGRAM main
USE, INTRINSIC :: IEEE_ARITHMETIC, ONLY: IEEE_QUIET_NAN
USE, INTRINSIC :: IEEE_ARITHMETIC, ONLY: IEEE_VALUE
USE Display_Method, ONLY: Display
USE Display_Method, ONLY: DisplayProfileTerminal
USE Display_Method, ONLY: setDisplayProfile
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: stdout
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "Display_test_12.txt"
CHARACTER(1), PARAMETER :: esc = ACHAR(27)
CHARACTER(*), PARAMETER :: codeNeg = esc//"[91m"
CHARACTER(*), PARAMETER :: codeZero = esc//"[90m"
CHARACTER(*), PARAMETER :: codeNaN = esc//"[41m"
INTEGER(I4B) :: u, n, ii, nrow, ndot
REAL(DFP) :: big(10, 12)
CHARACTER(200) :: lines(40)
LOGICAL :: aligned, onlyColon

big = RESHAPE([(REAL(ii, DFP), ii=1, 120)], [10, 12])
! Entry (9, 11) needs fewer digits than the others
big(9, 11) = 1.0E-3_DFP

! Send stdout to a file, so that the shortened form can be read back
CALL setDisplayProfile(DisplayProfileTerminal, color="NEVER")
OPEN (UNIT=stdout, FILE=fname, STATUS="REPLACE", ACTION="WRITE")
CALL Display(val=big, msg="big")
CLOSE (stdout)
OPEN (NEWUNIT=u, FILE=fname, STATUS="OLD", ACTION="READ")
CALL ReadLines(u, lines, n)
OPEN (NEWUNIT=u, FILE=fname, STATUS="OLD", ACTION="READ")
CLOSE (u, STATUS="DELETE")
OPEN (UNIT=stdout, FILE="/dev/stdout", ACTION="WRITE")

CALL ReadCut(lines(1:n), nrow, ndot, aligned, onlyColon)

! Test 1: one box holds the four corners and the dots
CALL OK(nrow .EQ. 9, "cut matrix: 8 rows and a row of dots")
CALL OK(onlyColon, "cut matrix: row of colons")

! Test 2: all rows have the same width and the dots are aligned
CALL OK(ndot .EQ. 8, "cut matrix: 8 rows with dots")
CALL OK(aligned, "cut matrix: same width, dots in one column")

! Test 3: colors of entries
CALL TestColors()

CALL setDisplayProfile(DisplayProfileTerminal)

CONTAINS

! Displays a 2 by 2 matrix with colors on and checks its entries
SUBROUTINE TestColors()
  REAL(DFP) :: small(2, 2)
  CHARACTER(200) :: buf(10)
  INTEGER(I4B) :: iunit, nline, k

  ! Test 3: negative, zero and NaN entries get their own colors
  small(1, 1) = -1.0_DFP
  small(2, 1) = 0.0_DFP
  small(1, 2) = 2.0_DFP
  small(2, 2) = IEEE_VALUE(1.0_DFP, IEEE_QUIET_NAN)
  CALL setDisplayProfile(DisplayProfileTerminal, color="ALWAYS")
  OPEN (NEWUNIT=iunit, STATUS="SCRATCH", ACTION="READWRITE")
  CALL Display(val=small, msg="small", unitNo=iunit)
  CALL ReadLines(iunit, buf, nline)
  CALL OK(INDEX(buf(3), codeNeg) .GT. 0, "color: negative entry")
  CALL OK(INDEX(buf(4), codeZero) .GT. 0, "color: zero entry")
  CALL OK(INDEX(buf(4), codeNaN) .GT. 0, "color: NaN entry")
  CALL OK(COUNT([(buf(3) (k:k) .EQ. esc, k=1, 200)]) .EQ. 2, &
          "color: positive entry has no color")
END SUBROUTINE TestColors

! Reads the rows of a cut matrix; lines 1 and 2 are the title and
! its underline. Counts the rows and the rows with "...".
! aligned is true if all rows have the same width and "..." is at
! the same position in each row.
SUBROUTINE ReadCut(buf, nr, nd, aligned, colons)
  CHARACTER(200), INTENT(IN) :: buf(:)
  INTEGER(I4B), INTENT(OUT) :: nr, nd
  LOGICAL, INTENT(OUT) :: aligned, colons
  INTEGER(I4B) :: k, pos(SIZE(buf))
  LOGICAL :: eqLen

  nr = 0
  nd = 0
  eqLen = .TRUE.
  colons = .FALSE.
  rowLoop: DO k = 3, SIZE(buf)
    IF (LEN_TRIM(buf(k)) .EQ. 0) CYCLE rowLoop
    nr = nr + 1
    IF (LEN_TRIM(buf(k)) .NE. LEN_TRIM(buf(3))) eqLen = .FALSE.
    IF (VERIFY(buf(k), " :") .EQ. 0) THEN
      colons = .TRUE.
    ELSE
      nd = nd + 1
      pos(nd) = INDEX(buf(k), "...")
    END IF
  END DO rowLoop
  aligned = eqLen .AND. nd .GT. 0
  IF (aligned) aligned = ALL(pos(1:nd) .EQ. pos(1))
END SUBROUTINE ReadCut

! Reads all lines of iunit and closes it
SUBROUTINE ReadLines(iunit, buf, nline)
  INTEGER(I4B), INTENT(IN) :: iunit
  CHARACTER(200), INTENT(OUT) :: buf(:)
  INTEGER(I4B), INTENT(OUT) :: nline
  CHARACTER(200) :: line, msg
  INTEGER :: ios

  REWIND (iunit)
  buf = ""
  nline = 0
  readLoop: DO
    READ (iunit, "(A)", IOSTAT=ios, IOMSG=msg) line
    IF (ios .NE. 0) EXIT readLoop
    nline = nline + 1
    IF (nline .LE. SIZE(buf)) buf(nline) = line
  END DO readLoop
  CLOSE (iunit)
END SUBROUTINE ReadLines

END PROGRAM main
