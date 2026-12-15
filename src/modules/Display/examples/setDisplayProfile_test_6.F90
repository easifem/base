!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: setDisplayProfile sets ANSI colors with the argument color

PROGRAM main
USE Display_Method, ONLY: Display
USE Display_Method, ONLY: DisplayProfilePrint
USE Display_Method, ONLY: DisplayProfileTerminal
USE Display_Method, ONLY: setDisplayProfile
USE DisplayValue_Method, ONLY: GetDisplaySettings
USE DisplayValue_Method, ONLY: DisplaySettings_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(1), PARAMETER :: esc = ACHAR(27)
TYPE(DisplaySettings_) :: ds
INTEGER(I4B) :: u, n, i
REAL(DFP) :: mat(2, 2), vec(20)
CHARACTER(200) :: lines(30)
LOGICAL :: noEsc

mat = RESHAPE([1.0_DFP, -3.0_DFP, 2.5_DFP, 4.0_DFP], [2, 2])
vec = [(REAL(i, DFP), i=1, 20)]

! Test 1: the terminal profile uses "AUTO", the print profile "NEVER"
CALL setDisplayProfile(DisplayProfileTerminal)
ds = GetDisplaySettings()
CALL OK(TRIM(ds%color) .EQ. "AUTO", "terminal profile: color AUTO")
CALL setDisplayProfile(DisplayProfilePrint)
ds = GetDisplaySettings()
CALL OK(TRIM(ds%color) .EQ. "NEVER", "print profile: color NEVER")

! Test 2: the argument color is stored in upper case
CALL setDisplayProfile(DisplayProfileTerminal, color="always")
ds = GetDisplaySettings()
CALL OK(TRIM(ds%color) .EQ. "ALWAYS", "color: always -> ALWAYS")

! Test 3: "AUTO" writes no escape codes in a file
CALL setDisplayProfile(DisplayProfileTerminal, color="AUTO")
OPEN (NEWUNIT=u, STATUS="SCRATCH", ACTION="READWRITE")
CALL Display(mat, "mat = ", unitNo=u)
CALL Display(1.5_DFP, "x = ", unitNo=u)
CALL ReadLines(u, lines, n)
noEsc = ALL(INDEX(lines(1:n), esc) .EQ. 0)
CALL OK(noEsc, "AUTO: no escape codes in a file")

! Test 4: "ALWAYS" colors the title of a matrix
CALL setDisplayProfile(DisplayProfileTerminal, color="ALWAYS")
OPEN (NEWUNIT=u, STATUS="SCRATCH", ACTION="READWRITE")
CALL Display(mat, "mat = ", unitNo=u)
CALL ReadLines(u, lines, n)
CALL OK(INDEX(lines(1), esc) .GT. 0, "ALWAYS: title has escape codes")
CALL OK(INDEX(lines(3), esc) .EQ. 0, "ALWAYS: values have no codes")

! Test 5: without codes, the colored output equals the plain output
BLOCK
  CHARACTER(200) :: plain(30)
  INTEGER(I4B) :: m

  CALL setDisplayProfile(DisplayProfileTerminal, color="NEVER")
  OPEN (NEWUNIT=u, STATUS="SCRATCH", ACTION="READWRITE")
  CALL Display(mat, "mat = ", unitNo=u)
  CALL Display(1.5_DFP, "x = ", unitNo=u)
  CALL ReadLines(u, plain, m)

  CALL setDisplayProfile(DisplayProfileTerminal, color="ALWAYS")
  OPEN (NEWUNIT=u, STATUS="SCRATCH", ACTION="READWRITE")
  CALL Display(mat, "mat = ", unitNo=u)
  CALL Display(1.5_DFP, "x = ", unitNo=u)
  CALL ReadLines(u, lines, n)

  DO i = 1, n
    lines(i) = StripCodes(lines(i))
  END DO
  CALL OK(n .EQ. m, "ALWAYS: same number of lines")
  CALL OK(ALL(lines(1:n) .EQ. plain(1:m)), "ALWAYS: same text")
END BLOCK

! Test 6: a cut vector shows on stdout; check it by eye
CALL setDisplayProfile(DisplayProfileTerminal, color="ALWAYS")
CALL Display(vec, "vec = ", orient="row")
CALL Display(mat, "mat = ")

CALL setDisplayProfile(DisplayProfileTerminal)

CONTAINS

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

! Removes the ANSI escape codes ESC [ ... m from s
FUNCTION StripCodes(s) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: s
  CHARACTER(LEN(s)) :: ans
  INTEGER(I4B) :: j, k, e

  ans = ""
  j = 1
  k = 0
  charLoop: DO WHILE (j .LE. LEN(s))
    IF (s(j:j) .EQ. esc) THEN
      e = INDEX(s(j:), "m")
      IF (e .EQ. 0) EXIT charLoop
      j = j + e
      CYCLE charLoop
    END IF
    k = k + 1
    ans(k:k) = s(j:j)
    j = j + 1
  END DO charLoop
END FUNCTION StripCodes

END PROGRAM main
