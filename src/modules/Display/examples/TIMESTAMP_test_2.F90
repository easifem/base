!> author: Vikas Sharma, Ph. D.
! date: 2026-12-05
! summary: TIMESTAMP uses a 12 hour clock with 12 for hours 0 and 12

PROGRAM main
USE Display_Method, ONLY: TIMESTAMP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B) :: u, n
CHARACTER(80) :: lines(10)

OPEN (NEWUNIT=u, STATUS="SCRATCH", ACTION="READWRITE")

! values: year, month, day, zone, hour, minute, second, millisecond
CALL TIMESTAMP(unitNo=u, values=[2026, 12, 5, 0, 0, 30, 0, 0])
CALL TIMESTAMP(unitNo=u, values=[2026, 12, 5, 0, 0, 0, 0, 0])
CALL TIMESTAMP(unitNo=u, values=[2026, 12, 5, 0, 12, 0, 0, 0])
CALL TIMESTAMP(unitNo=u, values=[2026, 12, 5, 0, 12, 30, 0, 0])
CALL TIMESTAMP(unitNo=u, values=[2026, 12, 5, 0, 23, 59, 59, 999])
CALL TIMESTAMP(unitNo=u, values=[2026, 12, 5, 0, 9, 5, 7, 12])

CALL ReadLines(u, lines, n)
CALL OK(n .EQ. 6, "six lines")

! Test 1: the hour after midnight shows 12 AM
CALL OK(lines(1) .EQ. "5 December 2026  12:30:00.000 AM", "00:30")

! Test 2: exactly midnight and noon
CALL OK(lines(2) .EQ. "5 December 2026  12:00:00.000 Midnight", "00:00")
CALL OK(lines(3) .EQ. "5 December 2026  12:00:00.000 Noon", "12:00")

! Test 3: afternoon, evening and morning
CALL OK(lines(4) .EQ. "5 December 2026  12:30:00.000 PM", "12:30")
CALL OK(lines(5) .EQ. "5 December 2026  11:59:59.999 PM", "23:59")
CALL OK(lines(6) .EQ. "5 December 2026   9:05:07.012 AM", "09:05")

CONTAINS

! Reads all lines of iunit without leading blanks and closes it
SUBROUTINE ReadLines(iunit, buf, nline)
  INTEGER(I4B), INTENT(IN) :: iunit
  CHARACTER(80), INTENT(OUT) :: buf(:)
  INTEGER(I4B), INTENT(OUT) :: nline
  CHARACTER(80) :: line, msg
  INTEGER :: ios

  REWIND (iunit)
  buf = ""
  nline = 0
  readLoop: DO
    READ (iunit, "(A)", IOSTAT=ios, IOMSG=msg) line
    IF (ios .NE. 0) EXIT readLoop
    nline = nline + 1
    IF (nline .LE. SIZE(buf)) buf(nline) = ADJUSTL(line)
  END DO readLoop
  CLOSE (iunit)
END SUBROUTINE ReadLines

END PROGRAM main
