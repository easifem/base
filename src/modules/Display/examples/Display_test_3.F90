!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Display writes vectors as a column or as a row

PROGRAM main
USE Display_Method, ONLY: Display
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: DFPC
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B) :: u, n
CHARACTER(120) :: lines(40)

! Test 1: by default the vector is a column below the underlined message
BLOCK
  INTEGER(I4B) :: vec(3)

  vec = [10, 20, 30]
  OPEN (NEWUNIT=u, STATUS="SCRATCH", ACTION="READWRITE")
  CALL Display(val=vec, msg="vec", unitNo=u)
  CALL ReadLines(u, lines, n)
  CALL OK(n .EQ. 5, "integer column: five lines")
  CALL OK(lines(1) .EQ. "vec", "integer column: message")
  CALL OK(lines(2) .EQ. "---", "integer column: underline")
  CALL OK(ALL(lines(3:5) .EQ. ["10", "20", "30"]), &
          "integer column: values")
END BLOCK

! Test 2: orient="row"
BLOCK
  INTEGER(I4B) :: vec(3)

  vec = [10, 20, 30]
  OPEN (NEWUNIT=u, STATUS="SCRATCH", ACTION="READWRITE")
  CALL Display(val=vec, msg="vec", unitNo=u, orient="row")
  CALL Display(val=vec, msg="vec", unitNo=u, orient="R")
  CALL ReadLines(u, lines, n)
  CALL OK(n .EQ. 6, "integer row: three lines each")
  CALL OK(lines(1) .EQ. "vec", "integer row: message")
  CALL OK(lines(2) .EQ. "----------", "integer row: underline")
  CALL OK(lines(3) .EQ. "10  20  30", "integer row: values")
  CALL OK(lines(6) .EQ. "10  20  30", "integer row: orient=R")
END BLOCK

! Test 3: real vector
BLOCK
  REAL(DFP) :: vec(2)

  vec = [1.5_DFP, -2.25_DFP]
  OPEN (NEWUNIT=u, STATUS="SCRATCH", ACTION="READWRITE")
  CALL Display(val=vec, msg="vec", unitNo=u, orient="col")
  CALL ReadLines(u, lines, n)
  CALL OK(n .EQ. 4, "real column: four lines")
  CALL OK(lines(3) .EQ. "1.50000", "real column: first value")
  CALL OK(lines(4) .EQ. "-2.25000", "real column: second value")
END BLOCK

! Test 4: complex vector
BLOCK
  COMPLEX(DFPC) :: vec(2)

  vec(1) = CMPLX(1.0, 2.0, KIND=DFPC)
  vec(2) = CMPLX(3.0, -4.0, KIND=DFPC)
  OPEN (NEWUNIT=u, STATUS="SCRATCH", ACTION="READWRITE")
  CALL Display(val=vec, msg="vec", unitNo=u)
  CALL ReadLines(u, lines, n)
  CALL OK(n .EQ. 4, "complex column: four lines")
  CALL OK(lines(3) .EQ. "1.00000 + 2.00000i", "complex: first value")
  CALL OK(lines(4) .EQ. "3.00000 - 4.00000i", "complex: second value")
END BLOCK

! Test 5: logical vector
BLOCK
  LOGICAL(LGT) :: vec(3)

  vec = [.TRUE., .FALSE., .TRUE.]
  OPEN (NEWUNIT=u, STATUS="SCRATCH", ACTION="READWRITE")
  CALL Display(val=vec, msg="vec", unitNo=u, orient="row")
  CALL ReadLines(u, lines, n)
  CALL OK(n .EQ. 3, "logical row: three lines")
  CALL OK(lines(3) .EQ. "T  F  T", "logical row: values")
END BLOCK

! Test 6: a file always gets the whole vector, even with full=.FALSE.
BLOCK
  INTEGER(I4B) :: vec(20), ii

  vec = [(ii, ii=11, 30)]
  OPEN (NEWUNIT=u, STATUS="SCRATCH", ACTION="READWRITE")
  CALL Display(val=vec, msg="vec", unitNo=u, full=.FALSE.)
  CALL ReadLines(u, lines, n)
  CALL OK(n .EQ. 22, "file: all values")
  CALL OK(lines(3) .EQ. "11", "file: first value")
  CALL OK(lines(22) .EQ. "30", "file: last value")
END BLOCK

! Test 7: advance="NO" puts the next vector on the right
BLOCK
  INTEGER(I4B) :: vec(2)

  vec = [10, 20]
  OPEN (NEWUNIT=u, STATUS="SCRATCH", ACTION="READWRITE")
  CALL Display(val=vec, msg="aa", unitNo=u, advance="NO")
  CALL Display(val=vec + 1, msg="bb", unitNo=u, advance="YES")
  CALL ReadLines(u, lines, n)
  CALL OK(n .EQ. 4, "advance: four lines")
  CALL OK(lines(1) .EQ. "aa,  bb", "advance: messages")
  CALL OK(lines(3) .EQ. "10,  11", "advance: first row")
  CALL OK(lines(4) .EQ. "20,  21", "advance: second row")
END BLOCK

! Test 8: an empty vector gives the message and its underline
BLOCK
  INTEGER(I4B) :: ivec(0)
  REAL(DFP) :: rvec(0)

  OPEN (NEWUNIT=u, STATUS="SCRATCH", ACTION="READWRITE")
  CALL Display(val=ivec, msg="vec", unitNo=u)
  CALL Display(val=rvec, msg="vec", unitNo=u)
  CALL ReadLines(u, lines, n)
  CALL OK(n .EQ. 4, "empty: two lines each")
  CALL OK(lines(1) .EQ. "vec" .AND. lines(2) .EQ. "---", &
          "empty integer vector")
  CALL OK(lines(3) .EQ. "vec" .AND. lines(4) .EQ. "---", &
          "empty real vector")
END BLOCK

CONTAINS

! Reads all lines of u, left-adjusted, and closes it
SUBROUTINE ReadLines(u, lines, n)
  INTEGER(I4B), INTENT(IN) :: u
  CHARACTER(*), INTENT(OUT) :: lines(:)
  INTEGER(I4B), INTENT(OUT) :: n
  CHARACTER(LEN(lines)) :: buffer
  INTEGER :: ios

  REWIND (u)
  lines = ""
  n = 0
  DO
    READ (u, "(A)", IOSTAT=ios) buffer
    IF (ios .NE. 0) EXIT
    n = n + 1
    IF (n .LE. SIZE(lines)) lines(n) = ADJUSTL(buffer)
  END DO
  CLOSE (u)
END SUBROUTINE ReadLines

END PROGRAM main
