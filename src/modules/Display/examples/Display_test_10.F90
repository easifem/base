!> author: Vikas Sharma, Ph. D.
! date: 2026-12-05
! summary: Display in an OpenMP parallel region

PROGRAM main
USE Display_Method, ONLY: Display
USE DisplayValue_Method, ONLY: GetDisplaySettings
USE DisplayValue_Method, ONLY: DisplaySettings_
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(DisplaySettings_) :: ds
INTEGER(I4B) :: u, n
INTEGER(I4B) :: vec(3)
LOGICAL :: styleOk, linesOk
CHARACTER(80) :: lines(10)

vec = [10, 20, 30]

! The first call loads the profile in the main thread
OPEN (NEWUNIT=u, STATUS="SCRATCH", ACTION="READWRITE")
CALL Display(msg="main thread", unitNo=u)
CLOSE (u)

styleOk = .TRUE.
linesOk = .TRUE.

!$OMP PARALLEL NUM_THREADS(4) DEFAULT(SHARED) PRIVATE(u, ds, n, lines) &
!$OMP REDUCTION(.AND.:styleOk, linesOk)
OPEN (NEWUNIT=u, STATUS="SCRATCH", ACTION="READWRITE")
CALL Display(val=vec, msg="v", unitNo=u)
ds = GetDisplaySettings()
styleOk = styleOk .AND. (TRIM(ds%style) .EQ. "UNDERLINE")
CALL ReadLines(u, lines, n)
linesOk = linesOk .AND. (n .EQ. 5) .AND. (lines(3) .EQ. "10")
!$OMP END PARALLEL

! Test 1: every thread uses DisplayProfileTerminal
CALL OK(styleOk, "every thread: style UNDERLINE")

! Test 2: every thread writes the full vector
CALL OK(linesOk, "every thread: five lines")

CONTAINS

! Reads all lines of iunit and closes it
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
    IF (nline .LE. SIZE(buf)) buf(nline) = line
  END DO readLoop
  CLOSE (iunit)
END SUBROUTINE ReadLines

END PROGRAM main
