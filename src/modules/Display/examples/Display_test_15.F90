!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Side by side values keep their titles on a terminal
!
! Description:
!   A value displayed with advance "NO" waits on the line for the next
!   value. With the card layout, the next value lost its title: it was
!   prepared as a card, but written in the plain layout.

PROGRAM main
USE Display_Method, ONLY: Display
USE Display_Method, ONLY: DisplayProfileTerminal
USE Display_Method, ONLY: setDisplayProfile
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: stdout
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "Display_test_15.txt"
CHARACTER(*), PARAMETER :: corner = CHAR(226)//CHAR(149)//CHAR(173)
CHARACTER(2000) :: lines(60)
INTEGER(I4B) :: n, v(3), w(3), k(3, 2)
LOGICAL :: isok

v = [2, 3, 1]
w = [3, 1, 2]
k = RESHAPE([1, 2, 3, 4, 5, 6], [3, 2])

! "ALWAYS" turns colors on for the file that stands for stdout
CALL setDisplayProfile(DisplayProfileTerminal, color="ALWAYS")

! Test 1: a vector beside a vector
CALL Capture("vector", lines, n)
isok = INDEX(lines(1), "vfirst") .GT. 0 &
       .AND. INDEX(lines(1), "wsecond") .GT. 0
CALL OK(isok, "both titles of two vectors are on the first line")
CALL OK(.NOT. HasLine(lines, n, corner), "no card beside a vector")

! Test 2: a matrix beside a vector
CALL Capture("matrix", lines, n)
isok = INDEX(lines(1), "vfirst") .GT. 0 &
       .AND. INDEX(lines(1), "ksecond") .GT. 0
CALL OK(isok, "both titles of a vector and a matrix are on the first line")

! Test 3: after the line has ended, the next value is a card again
CALL Capture("ended", lines, n)
CALL OK(HasLine(lines, n, "wsecond") .AND. HasLine(lines, n, corner), &
        "card after the end of the line")

CALL setDisplayProfile(DisplayProfileTerminal)

CONTAINS

! Displays v with advance "NO" and then another value on stdout, sent to
! a file, and reads the lines back
SUBROUTINE Capture(what, buf, nline)
  CHARACTER(*), INTENT(IN) :: what
  CHARACTER(2000), INTENT(OUT) :: buf(:)
  INTEGER(I4B), INTENT(OUT) :: nline
  INTEGER(I4B) :: u, ios
  CHARACTER(200) :: emsg

  OPEN (UNIT=stdout, FILE=fname, STATUS="REPLACE", ACTION="WRITE")
  CALL Display(val=v, msg="vfirst = ", advance="NO")
  SELECT CASE (what)
  CASE ("vector")
    CALL Display(val=w, msg="wsecond = ")
  CASE ("matrix")
    CALL Display(val=k, msg="ksecond = ", advance="DOUBLE")
  CASE DEFAULT
    CALL Display("")
    CALL Display(val=w, msg="wsecond = ")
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

END PROGRAM main
