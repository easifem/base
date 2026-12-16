!> author: Vikas Sharma, Ph. D.
! date: 2026-12-05
! summary: setDisplayProfile keeps combined styles longer than 9 characters

PROGRAM main
USE Display_Method, ONLY: DisplayValue
USE Display_Method, ONLY: DisplayProfileTerminal
USE Display_Method, ONLY: setDisplayProfile
USE DisplayValue_Method, ONLY: GetDisplaySettings
USE DisplayValue_Method, ONLY: DisplaySettings_
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(DisplaySettings_) :: ds
INTEGER(I4B) :: u, n
INTEGER(I4B) :: mat(2, 2)
CHARACTER(80) :: lines(10)

mat = RESHAPE([1, 3, 2, 4], [2, 2])

! Test 1: the style "ABOVE & NUMBER" is stored in full
CALL setDisplayProfile(DisplayProfileTerminal, style="ABOVE & NUMBER")
ds = GetDisplaySettings()
CALL OK(TRIM(ds%style) .EQ. "ABOVE & NUMBER", "style: ABOVE & NUMBER")

! Test 2: DisplayValue puts the title above and numbers rows and columns
OPEN (NEWUNIT=u, STATUS="SCRATCH", ACTION="READWRITE")
CALL DisplayValue(title="A", x=mat, unit=u)
CALL ReadLines(u, lines, n)
CALL OK(n .EQ. 4, "ABOVE & NUMBER: four lines")
CALL OK(TRIM(ADJUSTL(lines(1))) .EQ. "A", "ABOVE & NUMBER: title above")

! Test 3: the style "*UNDERLINE" is stored in full
CALL setDisplayProfile(DisplayProfileTerminal, style="*UNDERLINE")
ds = GetDisplaySettings()
CALL OK(TRIM(ds%style) .EQ. "*UNDERLINE", "style: *UNDERLINE")

CALL setDisplayProfile(DisplayProfileTerminal)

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
