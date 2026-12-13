!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Vectors and matrices as cards on a terminal

PROGRAM main
USE Display_Method, ONLY: Display
USE Display_Method, ONLY: DisplayProfileTerminal
USE Display_Method, ONLY: setDisplayProfile
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: stdout
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "Display_test_14.txt"
CHARACTER(*), PARAMETER :: corner = CHAR(226)//CHAR(149)//CHAR(173)
CHARACTER(*), PARAMETER :: times = CHAR(195)//CHAR(151)
CHARACTER(*), PARAMETER :: halfcircle = CHAR(238)//CHAR(130)//CHAR(182)
INTEGER(I4B) :: ii
REAL(DFP) :: a(12, 15), v(20)
REAL(DFP) :: k(3, 3)

a = RESHAPE([(REAL(ii, DFP), ii=1, 180)], [12, 15])
v = [(REAL(ii, DFP), ii=1, 20)]
k = 1.0_DFP

! The terminal profile writes cards where colors are on;
! "ALWAYS" turns colors on for the file that stands for stdout
CALL CheckSquare()
CALL CheckRound()
CALL CheckNoCard()

CALL setDisplayProfile(DisplayProfileTerminal)

CONTAINS

! Tests 1 to 5: cards with square ends
SUBROUTINE CheckSquare()
  CHARACTER(2000) :: lines(60)
  INTEGER(I4B) :: n
  LOGICAL :: isok

  CALL setDisplayProfile(DisplayProfileTerminal, color="ALWAYS", &
                         shape="SQUARE")

  ! Test 1: the header has the name, the shape, the type and a note
  CALL Capture("matrix", lines, n)
  isok = INDEX(lines(1), "a ") .GT. 0
  isok = isok .AND. INDEX(lines(1), "12"//times//"15") .GT. 0
  isok = isok .AND. INDEX(lines(1), "Matrix{Real64}") .GT. 0
  isok = isok .AND. INDEX(lines(1), "showing 8 of 12 rows") .GT. 0
  CALL OK(isok, "card: header of a shortened matrix")

  ! Test 2: a box with rounded corners, lines of one width
  CALL OK(HasLine(lines, n, corner), "card: rounded corner")
  CALL OK(SameWidth(lines, n), "card: all lines of the box align")

  ! Test 3: a shortened matrix ends with a summary
  CALL OK(HasLine(lines, n, "nnz"), "card: summary of a shortened matrix")

  ! Test 4: a short matrix has no summary, unless stats is true
  CALL Capture("short", lines, n)
  CALL OK(.NOT. HasLine(lines, n, "nnz"), "card: no summary")
  CALL Capture("stats", lines, n)
  CALL OK(HasLine(lines, n, "nnz"), "card: summary with stats")

  ! Test 5: a shortened vector
  CALL Capture("vector", lines, n)
  isok = INDEX(lines(1), "20-element") .GT. 0
  isok = isok .AND. INDEX(lines(1), "showing 8 of 20") .GT. 0
  CALL OK(isok .AND. SameWidth(lines, n), "card: shortened vector")
END SUBROUTINE CheckSquare

! Test 6: round ends are half circles of the Nerd Fonts
SUBROUTINE CheckRound()
  CHARACTER(2000) :: lines(60)
  INTEGER(I4B) :: n

  CALL setDisplayProfile(DisplayProfileTerminal, color="ALWAYS", &
                         shape="ROUND")
  CALL Capture("matrix", lines, n)
  CALL OK(INDEX(lines(1), halfcircle) .GT. 0 .AND. SameWidth(lines, n), &
          "card: round ends")
END SUBROUTINE CheckRound

! Tests 7 and 8: no card for the layout PLAIN, for advance "NO" and
! without colors
SUBROUTINE CheckNoCard()
  CHARACTER(2000) :: lines(60)
  INTEGER(I4B) :: n

  CALL setDisplayProfile(DisplayProfileTerminal, color="ALWAYS", &
                         layout="PLAIN")
  CALL Capture("matrix", lines, n)
  CALL OK(.NOT. HasLine(lines, n, corner), "card: layout PLAIN")
  CALL setDisplayProfile(DisplayProfileTerminal, color="ALWAYS")
  CALL Capture("noadvance", lines, n)
  CALL OK(.NOT. HasLine(lines, n, corner), "card: advance NO")
  CALL setDisplayProfile(DisplayProfileTerminal, color="NEVER")
  CALL Capture("matrix", lines, n)
  CALL OK(.NOT. HasLine(lines, n, corner), "card: no colors, no card")
END SUBROUTINE CheckNoCard

! Displays one value on stdout, sent to a file, and reads it back
SUBROUTINE Capture(what, buf, nline)
  CHARACTER(*), INTENT(IN) :: what
  CHARACTER(2000), INTENT(OUT) :: buf(:)
  INTEGER(I4B), INTENT(OUT) :: nline
  INTEGER(I4B) :: u, ios
  CHARACTER(200) :: emsg

  OPEN (UNIT=stdout, FILE=fname, STATUS="REPLACE", ACTION="WRITE")
  SELECT CASE (what)
  CASE ("matrix")
    CALL Display(val=a, msg="a = ")
  CASE ("vector")
    CALL Display(val=v, msg="v = ")
  CASE ("stats")
    CALL Display(val=k, msg="k = ", stats=.TRUE.)
  CASE ("noadvance")
    CALL Display(val=a, msg="a = ", advance="NO")
    CALL Display("")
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
  CHARACTER(2000), INTENT(OUT) :: buf(:)
  INTEGER(I4B), INTENT(OUT) :: nline
  CHARACTER(2000) :: line
  CHARACTER(200) :: msg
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

! True if one of the first nline lines contains s
FUNCTION HasLine(buf, nline, s) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: buf(:), s
  INTEGER(I4B), INTENT(IN) :: nline
  LOGICAL :: ans
  INTEGER(I4B) :: i
  ans = .FALSE.
  DO i = 1, MIN(nline, SIZE(buf))
    IF (INDEX(buf(i), s) .GT. 0) ans = .TRUE.
  END DO
END FUNCTION HasLine

! True if all lines from the top to the bottom of the box have the
! same width on the terminal
FUNCTION SameWidth(buf, nline) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: buf(:)
  INTEGER(I4B), INTENT(IN) :: nline
  LOGICAL :: ans
  INTEGER(I4B) :: i, w, i1
  ans = .FALSE.
  i1 = 0
  DO i = 1, MIN(nline, SIZE(buf))
    IF (INDEX(buf(i), corner) .GT. 0) i1 = i
  END DO
  IF (i1 .EQ. 0) RETURN
  w = Width(buf(i1))
  ans = .TRUE.
  lineLoop: DO i = i1 + 1, MIN(nline, SIZE(buf))
    IF (LEN_TRIM(buf(i)) .EQ. 0) EXIT lineLoop
    IF (Width(buf(i)) .NE. w) ans = .FALSE.
  END DO lineLoop
END FUNCTION SameWidth

! Number of columns that s fills on a terminal
FUNCTION Width(s) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: s
  INTEGER(I4B) :: ans
  INTEGER(I4B) :: i, c
  LOGICAL :: incode
  ans = 0
  incode = .FALSE.
  DO i = 1, LEN_TRIM(s)
    c = ICHAR(s(i:i))
    IF (incode) THEN
      incode = s(i:i) .NE. "m"
    ELSE IF (c .EQ. 27) THEN
      incode = .TRUE.
    ELSE IF (IAND(c, 192) .NE. 128) THEN
      ans = ans + 1
    END IF
  END DO
END FUNCTION Width

END PROGRAM main
