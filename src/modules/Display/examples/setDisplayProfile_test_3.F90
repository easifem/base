!> author: Vikas Sharma, Ph. D.
! date: 2026-12-05
! summary: The display profiles hold legal and complete settings

PROGRAM main
USE Display_Method, ONLY: Display
USE Display_Method, ONLY: DisplayProfilePrint
USE Display_Method, ONLY: DisplayProfileTerminal
USE Display_Method, ONLY: setDisplayProfile
USE DisplayValue_Method, ONLY: GetDisplaySettings
USE DisplayValue_Method, ONLY: SetDisplaySettings
USE DisplayValue_Method, ONLY: DisplaySettings_
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B) :: u, n
CHARACTER(80) :: lines(5)
TYPE(DisplaySettings_) :: ds

! Test 1: the terminal profile has legal trim, matsep and zeroas
CALL OK(DisplayProfileTerminal%trim .EQ. "NO", "terminal: trim")
CALL OK(DisplayProfileTerminal%matseplen .EQ. 3, "terminal: matseplen")
CALL OK(DisplayProfileTerminal%matsep(1:3) .EQ. ",  ", &
        "terminal: matsep")
CALL OK(DisplayProfileTerminal%zaslen .EQ. 0, "terminal: zaslen")

! Test 2: the print profile has the same settings
CALL OK(DisplayProfilePrint%trim .EQ. "NO", "print: trim")
CALL OK(DisplayProfilePrint%matseplen .EQ. 3, "print: matseplen")
CALL OK(DisplayProfilePrint%zaslen .EQ. 0, "print: zaslen")

! Test 3: both profiles show a zero as a number
OPEN (NEWUNIT=u, STATUS="SCRATCH", ACTION="READWRITE")
CALL setDisplayProfile(DisplayProfileTerminal)
CALL Display(val=0_I4B, msg="n=", unitNo=u)
CALL setDisplayProfile(DisplayProfilePrint)
CALL Display(val=0_I4B, msg="n=", unitNo=u)
CALL ReadLines(u, lines, n)
CALL OK(n .EQ. 2, "zero: two lines")
CALL OK(lines(1) .EQ. "n=0", "zero: terminal")
CALL OK(lines(2) .EQ. "n=0", "zero: print")

! Test 4: a comma and two blanks separate items on the same line
OPEN (NEWUNIT=u, STATUS="SCRATCH", ACTION="READWRITE")
CALL setDisplayProfile(DisplayProfileTerminal)
CALL Display(msg="a", unitNo=u, advance=.FALSE.)
CALL Display(msg="b", unitNo=u)
CALL ReadLines(u, lines, n)
CALL OK(n .EQ. 1, "matsep: one line")
CALL OK(lines(1) .EQ. "a,  b", "matsep: text")

! Test 5: SetDisplaySettings replaces an illegal trim by AUTO
CALL SetDisplaySettings(DisplaySettings_(trim="BAD"))
ds = GetDisplaySettings()
CALL OK(ds%trim .EQ. "AUTO", "illegal trim: set to AUTO")

! Test 6: SetDisplaySettings keeps a legal trim in upper case
CALL SetDisplaySettings(DisplaySettings_(trim="yes"))
ds = GetDisplaySettings()
CALL OK(ds%trim .EQ. "YES", "legal trim: upper case")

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
