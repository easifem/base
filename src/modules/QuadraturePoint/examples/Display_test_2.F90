!> author: Vikas Sharma, Ph. D.
! date: 2026-12-17
! summary: Display of quadrature points as a plain table and as a card

PROGRAM main
USE BaseType, ONLY: QuadraturePoint_
USE Display_Method, ONLY: DisplayProfileTerminal
USE Display_Method, ONLY: SetDisplayProfile
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: stdout
USE QuadraturePoint_Method, ONLY: Display
USE QuadraturePoint_Method, ONLY: Initiate
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "Display_test_2.txt"
CHARACTER(*), PARAMETER :: corner = CHAR(226)//CHAR(149)//CHAR(173)
INTEGER(I4B), PARAMETER :: maxLine = 60
TYPE(QuadraturePoint_) :: obj, long, empty
REAL(DFP) :: pts(3, 4), longpts(2, 12)
CHARACTER(1000) :: lines(maxLine)
INTEGER(I4B) :: ii, n

! Rule with 4 points on a triangle, one weight is negative
pts(:, 1) = [1.0_DFP / 3.0_DFP, 1.0_DFP / 3.0_DFP, -0.28125_DFP]
pts(:, 2) = [0.6_DFP, 0.2_DFP, 25.0_DFP / 96.0_DFP]
pts(:, 3) = [0.2_DFP, 0.6_DFP, 25.0_DFP / 96.0_DFP]
pts(:, 4) = [0.2_DFP, 0.2_DFP, 25.0_DFP / 96.0_DFP]
CALL Initiate(obj=obj, points=pts)

longpts(1, :) = [(REAL(ii, DFP), ii=1, 12)]
longpts(2, :) = 0.5_DFP
CALL Initiate(obj=long, points=longpts)

! Show the table on the screen
CALL Display(obj, msg="quadrature points:")
CALL Display(long, msg="long rule:")

! Test 1: a file gets the plain table
CALL WriteFile(obj)
CALL OK(lines(1) .EQ. "quad:  (4 points, 2D)", "plain: title")
CALL OK(lines(2) .EQ. "  #         x1         x2          w", &
        "plain: names of the columns")
CALL OK(lines(4) .EQ. "  1   0.333333   0.333333  -0.281250", &
        "plain: first point")
CALL OK(lines(9) .EQ. "sum(w)   0.500000", "plain: sum of weights")
CALL OK(lines(10) .EQ. "min(w)  -0.281250", "plain: minimum weight")
CALL OK(lines(11) .EQ. "max(w)   0.260417", "plain: maximum weight")
CALL OK(n .EQ. 11, "plain: number of lines")

! Test 2: a file gets every point of a long rule
CALL WriteFile(long)
CALL OK(n .EQ. 19, "plain: a file gets every point")

! Test 3: an object without points
CALL WriteFile(empty)
CALL OK(n .EQ. 1 .AND. lines(1) .EQ. "quad: (empty)", "empty object")

! Test 4: stdout shows 8 points and a row of dots, unless full is true
CALL SetDisplayProfile(DisplayProfileTerminal, color="NEVER")
CALL Capture(long, .FALSE.)
CALL OK(n .EQ. 16, "stdout: 8 of 12 points and a row of dots")
CALL OK(INDEX(lines(8), ":") .GT. 0, "stdout: row of dots")
CALL OK(INDEX(lines(16), "max(w)") .EQ. 1, "stdout: summary")
CALL Capture(long, .TRUE.)
CALL OK(n .EQ. 19, "stdout: every point with full")

! Test 5: with colors on, stdout shows a card
CALL SetDisplayProfile(DisplayProfileTerminal, color="ALWAYS", &
                       shape="SQUARE")
CALL Capture(obj, .FALSE.)
CALL OK(INDEX(lines(1), "4 points") .GT. 0, "card: header")
CALL OK(INDEX(lines(2), corner) .GT. 0, "card: rounded corner")
CALL OK(SameWidth(2, 9), "card: all lines of the box align")
CALL OK(n .EQ. 12, "card: one line for each entry of the summary")
CALL OK(SameWidth(10, 12), "card: the summary aligns")

CALL Capture(long, .FALSE.)
CALL OK(INDEX(lines(1), "showing 8 of 12 points") .GT. 0, "card: note")
CALL OK(SameWidth(2, 14), "card: a shortened box aligns")

CALL SetDisplayProfile(DisplayProfileTerminal)

CONTAINS

! Displays quad in a file and reads the file into lines
SUBROUTINE WriteFile(quad)
  TYPE(QuadraturePoint_), INTENT(IN) :: quad
  INTEGER(I4B) :: iunit

  OPEN (NEWUNIT=iunit, FILE=fname, STATUS="REPLACE", ACTION="WRITE")
  CALL Display(quad, msg="quad:", unitno=iunit)
  CLOSE (iunit)
  CALL ReadLines()
END SUBROUTINE WriteFile

! Displays quad on stdout, sent to a file, and reads the file into lines
SUBROUTINE Capture(quad, full)
  TYPE(QuadraturePoint_), INTENT(IN) :: quad
  LOGICAL, INTENT(IN) :: full
  INTEGER(I4B) :: ios
  CHARACTER(200) :: emsg

  OPEN (UNIT=stdout, FILE=fname, STATUS="REPLACE", ACTION="WRITE")
  CALL Display(quad, msg="quad:", full=full)
  CLOSE (stdout)
  CALL ReadLines()
  ! Append if stdout is a file; a pipe or a terminal cannot seek
  OPEN (UNIT=stdout, FILE="/dev/stdout", ACTION="WRITE", &
        POSITION="APPEND", IOSTAT=ios, IOMSG=emsg)
  IF (ios .NE. 0) OPEN (UNIT=stdout, FILE="/dev/stdout", ACTION="WRITE")
END SUBROUTINE Capture

! Reads the file into lines, sets n, and deletes the file
SUBROUTINE ReadLines()
  INTEGER(I4B) :: iunit, ios
  CHARACTER(1000) :: aline
  CHARACTER(200) :: emsg

  lines = ""
  n = 0
  OPEN (NEWUNIT=iunit, FILE=fname, STATUS="OLD", ACTION="READ")
  readLoop: DO
    READ (iunit, "(A)", IOSTAT=ios, IOMSG=emsg) aline
    IF (ios .NE. 0) EXIT readLoop
    n = n + 1
    IF (n .LE. maxLine) lines(n) = aline
  END DO readLoop
  CLOSE (iunit, STATUS="DELETE")
END SUBROUTINE ReadLines

! True if the lines i1 to i2 have the same width on the terminal
FUNCTION SameWidth(i1, i2) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: i1, i2
  LOGICAL :: ans
  INTEGER(I4B) :: i

  ans = Width(lines(i1)) .GT. 0
  DO i = i1 + 1, i2
    ans = ans .AND. (Width(lines(i)) .EQ. Width(lines(i1)))
  END DO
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
