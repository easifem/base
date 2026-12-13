!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Shortened arrays show their shape, type and real indices

PROGRAM main
USE Display_Method, ONLY: Display
USE Display_Method, ONLY: DisplayProfileTerminal
USE Display_Method, ONLY: setDisplayProfile
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: stdout
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "Display_test_13.txt"
INTEGER(I4B) :: n, ii
REAL(DFP) :: a(12, 15), v(20)
INTEGER(I4B) :: k(3, 3)
CHARACTER(200) :: lines(40)

a = RESHAPE([(REAL(ii, DFP), ii=1, 180)], [12, 15])
v = [(REAL(ii, DFP), ii=1, 20)]
k = 1

CALL setDisplayProfile(DisplayProfileTerminal, color="NEVER")

! Test 1: the title of a shortened matrix ends with its shape and type
CALL Capture("matrix", lines, n)
CALL OK(INDEX(lines(1), "a =  (12x15, Real64)") .GT. 0, &
        "matrix: title has shape and type")

! Test 2: the title of a shortened vector ends with its length and type
CALL Capture("vector", lines, n)
CALL OK(INDEX(lines(1), "v =  (20, Real64)") .GT. 0, &
        "vector: title has length and type")

! Test 3: a short matrix keeps its title as it is
CALL Capture("short", lines, n)
CALL OK(INDEX(lines(1), "(") .EQ. 0, "short matrix: title unchanged")

! Test 4: in the style NUMBER, rows and columns show their real index
CALL setDisplayProfile(DisplayProfileTerminal, color="NEVER", &
                       style="UNDERLINE & NUMBER")
CALL Capture("matrix", lines, n)
CALL OK(INDEX(lines(3), " 15") .GT. 0, "NUMBER: last column is 15")
CALL OK(INDEX(ADJUSTL(lines(n)), "12 ") .EQ. 1, "NUMBER: last row is 12")

CALL setDisplayProfile(DisplayProfileTerminal)

CONTAINS

! Displays one value on stdout, sent to a file, and reads it back
SUBROUTINE Capture(what, buf, nline)
  CHARACTER(*), INTENT(IN) :: what
  CHARACTER(200), INTENT(OUT) :: buf(:)
  INTEGER(I4B), INTENT(OUT) :: nline
  INTEGER(I4B) :: u, ios
  CHARACTER(200) :: emsg

  OPEN (UNIT=stdout, FILE=fname, STATUS="REPLACE", ACTION="WRITE")
  SELECT CASE (what)
  CASE ("matrix")
    CALL Display(val=a, msg="a = ")
  CASE ("vector")
    CALL Display(val=v, msg="v = ")
  CASE DEFAULT
    CALL Display(val=k, msg="k = ")
  END SELECT
  CLOSE (stdout)
  OPEN (NEWUNIT=u, FILE=fname, STATUS="OLD", ACTION="READ")
  CALL ReadLines(u, buf, nline)
  OPEN (NEWUNIT=u, FILE=fname, STATUS="OLD", ACTION="READ")
  CLOSE (u, STATUS="DELETE")
  ! Append if stdout is a file; a pipe or a terminal cannot seek
  OPEN (UNIT=stdout, FILE="/dev/stdout", ACTION="WRITE", &
        POSITION="APPEND", IOSTAT=ios, IOMSG=emsg)
  IF (ios .NE. 0) OPEN (UNIT=stdout, FILE="/dev/stdout", ACTION="WRITE")
END SUBROUTINE Capture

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
