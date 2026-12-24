!> author: Vikas Sharma, Ph. D.
! date: 2026-12-17
! summary: Display of element shape data as plain text and as cards

PROGRAM main
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: STElemShapeData_
USE Display_Method, ONLY: DisplayProfileTerminal
USE Display_Method, ONLY: SetDisplayProfile
USE ElemShapeData_Method, ONLY: Display
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: stdout
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "ElemshapeData_tutorial_4.txt"
CHARACTER(*), PARAMETER :: corner = CHAR(226)//CHAR(149)//CHAR(173)
INTEGER(I4B), PARAMETER :: maxLine = 200
TYPE(ElemShapeData_) :: cell
TYPE(STElemShapeData_) :: st
CHARACTER(1000) :: lines(maxLine)
INTEGER(I4B) :: ii, n

! Shape data with 10 nodes and 3 points, some arrays are not allocated
CALL SetData(cell)
CALL SetData(st)
st%nnt = 2
st%jt = 1.0_DFP
st%wt = 1.0_DFP
st%T = [0.75_DFP, 0.25_DFP]
st%dTdTheta = [-0.5_DFP, 0.5_DFP]
ALLOCATE (st%dNTdt(10, 2, 3), st%dNTdXt(10, 2, 2, 3))
st%dNTdt = 0.5_DFP
st%dNTdXt = -0.5_DFP

! Show the data on the screen
CALL Display(cell, "cell:")
CALL Display(st, "space-time:")

! Test 1: a file gets every point and node as plain text
CALL WriteFile(cell)
CALL OK(lines(1) .EQ. "cell:  (nsd 2, xidim 2, 10 nodes, 3 points)", &
        "plain: title")
CALL OK(lines(2) .EQ. &
        "not allocated: dNdXt, NLaplacian, thickness, normal", &
        "plain: arrays that are not allocated")
CALL OK(lines(4) .EQ. "ip 1 of 3", "plain: first point")
CALL OK(lines(5) .EQ. "x          0.250000  0.500000", "plain: coord")
CALL OK(lines(9) .EQ. "           0.000000  0.500000", &
        "plain: second row of the jacobian")
CALL OK(lines(10) .EQ. "  node         N   dN/dxi1   dN/dxi2", &
        "plain: names of the columns")
CALL OK(lines(23) .EQ. "   sum  1.000000  0.000000  0.000000", &
        "plain: sum over the nodes")
CALL OK(n .EQ. 68, "plain: a file gets everything")

! Test 2: stdout shows 2 points and 8 nodes, unless full is true
CALL SetDisplayProfile(DisplayProfileTerminal, color="NEVER")
CALL Capture(cell, .FALSE.)
CALL OK(n .EQ. 46, "stdout: 2 of 3 points, 8 of 10 nodes")
CALL OK(INDEX(lines(1), "showing 2 of 3 points") .GT. 0, "stdout: note")
CALL OK(.NOT. HasLine("ip 2 of 3"), "stdout: hidden point")
CALL Capture(cell, .TRUE.)
CALL OK(n .EQ. 68, "stdout: everything with full")

! Test 3: with colors on, stdout shows cards
CALL SetDisplayProfile(DisplayProfileTerminal, color="ALWAYS", &
                       shape="SQUARE")
CALL Capture(cell, .FALSE.)
CALL OK(HasLine(corner), "card: rounded corner")
CALL OK(BoxesAlign(), "card: all lines of each box align")
CALL Capture(st, .FALSE.)
CALL OK(HasLine("dT/dtheta"), "card: time data")
CALL OK(HasLine("dNT/dx2"), "card: space-time data")
CALL OK(BoxesAlign(), "card: space-time boxes align")

CALL SetDisplayProfile(DisplayProfileTerminal)

CONTAINS

! Fills the data that all tests use
SUBROUTINE SetData(obj)
  CLASS(ElemShapeData_), INTENT(INOUT) :: obj

  obj%nsd = 2
  obj%xidim = 2
  obj%nns = 10
  obj%nips = 3
  ALLOCATE (obj%N(10, 3), obj%dNdXi(10, 2, 3), obj%jacobian(2, 2, 3))
  ALLOCATE (obj%js(3), obj%ws(3), obj%coord(2, 3))
  obj%N = 0.1_DFP
  obj%dNdXi = 0.0_DFP
  obj%jacobian = 0.0_DFP
  obj%jacobian(1, 1, :) = 1.0_DFP
  obj%jacobian(2, 2, :) = 0.5_DFP
  obj%js = 0.5_DFP
  obj%ws = 1.0_DFP
  DO ii = 1, 3
    obj%coord(:, ii) = [0.25_DFP, 0.5_DFP]
  END DO
END SUBROUTINE SetData

! Displays obj in a file and reads the file into lines
SUBROUTINE WriteFile(obj)
  CLASS(ElemShapeData_), INTENT(IN) :: obj
  INTEGER(I4B) :: iunit

  OPEN (NEWUNIT=iunit, FILE=fname, STATUS="REPLACE", ACTION="WRITE")
  CALL Display(obj, msg="cell:", unitNo=iunit)
  CLOSE (iunit)
  CALL ReadLines()
END SUBROUTINE WriteFile

! Displays obj on stdout, sent to a file, and reads the file into lines
SUBROUTINE Capture(obj, full)
  CLASS(ElemShapeData_), INTENT(IN) :: obj
  LOGICAL, INTENT(IN) :: full
  INTEGER(I4B) :: ios
  CHARACTER(200) :: emsg

  OPEN (UNIT=stdout, FILE=fname, STATUS="REPLACE", ACTION="WRITE")
  CALL Display(obj, msg="cell:", full=full)
  CLOSE (stdout)
  CALL ReadLines()
  ! Append if stdout is a file; a pipe or a terminal cannot seek
  OPEN (UNIT=stdout, FILE="/dev/stdout", ACTION="WRITE", &
        POSITION="APPEND", IOSTAT=ios, IOMSG=emsg)
  IF (ios .NE. 0) OPEN (UNIT=stdout, FILE="/dev/stdout", ACTION="WRITE")
END SUBROUTINE Capture

! True if a line contains s
FUNCTION HasLine(s) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: s
  LOGICAL :: ans

  ans = ANY(INDEX(lines, s) .GT. 0)
END FUNCTION HasLine

! True if each box has lines of one width, from its top to its bottom
FUNCTION BoxesAlign() RESULT(ans)
  LOGICAL :: ans
  CHARACTER(*), PARAMETER :: bottom = CHAR(226)//CHAR(149)//CHAR(176)
  INTEGER(I4B) :: i, w

  ans = .TRUE.
  w = 0
  DO i = 1, MIN(n, maxLine)
    IF (INDEX(lines(i), corner) .GT. 0) w = Width(lines(i))
    IF (w .GT. 0) ans = ans .AND. (Width(lines(i)) .EQ. w)
    IF (INDEX(lines(i), bottom) .GT. 0) w = 0
  END DO
END FUNCTION BoxesAlign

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
