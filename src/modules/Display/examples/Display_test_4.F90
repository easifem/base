!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Display writes matrices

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

! Test 1: integer matrix below the underlined message
BLOCK
  INTEGER(I4B) :: mat(2, 2)

  mat = RESHAPE([1, 2, 3, 4], [2, 2])
  OPEN (NEWUNIT=u, STATUS="SCRATCH", ACTION="READWRITE")
  CALL Display(val=mat, msg="mat", unitNo=u)
  CALL ReadLines(u, lines, n)
  CALL OK(n .EQ. 4, "integer: four lines")
  CALL OK(lines(1) .EQ. "mat", "integer: message")
  CALL OK(lines(2) .EQ. "----", "integer: underline")
  CALL OK(lines(3) .EQ. "1  3", "integer: first row")
  CALL OK(lines(4) .EQ. "2  4", "integer: second row")
END BLOCK

! Test 2: real matrix
BLOCK
  REAL(DFP) :: mat(2, 2)

  mat = RESHAPE([1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP], [2, 2])
  OPEN (NEWUNIT=u, STATUS="SCRATCH", ACTION="READWRITE")
  CALL Display(val=mat, msg="mat", unitNo=u)
  CALL ReadLines(u, lines, n)
  CALL OK(n .EQ. 4, "real: four lines")
  CALL OK(lines(3) .EQ. "1.00000  3.00000", "real: first row")
  CALL OK(lines(4) .EQ. "2.00000  4.00000", "real: second row")
END BLOCK

! Test 3: complex matrix
BLOCK
  COMPLEX(DFPC) :: mat(1, 2)

  mat(1, 1) = CMPLX(1.0, 2.0, KIND=DFPC)
  mat(1, 2) = CMPLX(3.0, -4.0, KIND=DFPC)
  OPEN (NEWUNIT=u, STATUS="SCRATCH", ACTION="READWRITE")
  CALL Display(val=mat, msg="mat", unitNo=u)
  CALL ReadLines(u, lines, n)
  CALL OK(n .EQ. 3, "complex: three lines")
  CALL OK(lines(3) .EQ. "1.00000 + 2.00000i  3.00000 - 4.00000i", &
          "complex: row")
END BLOCK

! Test 4: logical matrix
BLOCK
  LOGICAL(LGT) :: mat(2, 2)

  mat = RESHAPE([.TRUE., .FALSE., .FALSE., .TRUE.], [2, 2])
  OPEN (NEWUNIT=u, STATUS="SCRATCH", ACTION="READWRITE")
  CALL Display(val=mat, msg="mat", unitNo=u)
  CALL ReadLines(u, lines, n)
  CALL OK(n .EQ. 4, "logical: four lines")
  CALL OK(lines(3) .EQ. "T  F", "logical: first row")
  CALL OK(lines(4) .EQ. "F  T", "logical: second row")
END BLOCK

! Test 5: a file always gets the whole matrix, even with full=.FALSE.
BLOCK
  INTEGER(I4B) :: mat(10, 10)

  mat = 7
  OPEN (NEWUNIT=u, STATUS="SCRATCH", ACTION="READWRITE")
  CALL Display(val=mat, msg="mat", unitNo=u, full=.FALSE.)
  CALL ReadLines(u, lines, n)
  CALL OK(n .EQ. 12, "file: all rows")
  CALL OK(lines(3) .EQ. "7"//REPEAT("  7", 9), "file: all columns")
END BLOCK

! Test 6: advance="NO" puts the next matrix on the right
BLOCK
  INTEGER(I4B) :: mat(2, 2)

  mat = RESHAPE([1, 2, 3, 4], [2, 2])
  OPEN (NEWUNIT=u, STATUS="SCRATCH", ACTION="READWRITE")
  CALL Display(val=mat, msg="a", unitNo=u, advance="NO")
  CALL Display(val=mat + 4_I4B, msg="b", unitNo=u, advance="YES")
  CALL ReadLines(u, lines, n)
  CALL OK(n .EQ. 4, "advance: four lines")
  CALL OK(lines(3) .EQ. "1  3,  5  7", "advance: first row")
  CALL OK(lines(4) .EQ. "2  4,  6  8", "advance: second row")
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
