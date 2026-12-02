!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Display writes rank 3 and rank 4 arrays slice by slice

PROGRAM main
USE Display_Method, ONLY: Display
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: DFPC
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B) :: u, n
CHARACTER(120) :: lines(40)

! Test 1: integer rank 3 array, one matrix per third index
BLOCK
  INTEGER(I4B) :: mat(2, 2, 2)

  mat = RESHAPE([1, 2, 3, 4, 5, 6, 7, 8], [2, 2, 2])
  OPEN (NEWUNIT=u, STATUS="SCRATCH", ACTION="READWRITE")
  CALL Display(val=mat, msg="a", unitNo=u)
  CALL ReadLines(u, lines, n)
  CALL OK(n .EQ. 8, "rank 3: four lines per slice")
  CALL OK(lines(1) .EQ. "a( :, :, 1 ) =", "rank 3: first message")
  CALL OK(lines(3) .EQ. "1  3", "rank 3: first slice, first row")
  CALL OK(lines(4) .EQ. "2  4", "rank 3: first slice, second row")
  CALL OK(lines(5) .EQ. "a( :, :, 2 ) =", "rank 3: second message")
  CALL OK(lines(7) .EQ. "5  7", "rank 3: second slice, first row")
  CALL OK(lines(8) .EQ. "6  8", "rank 3: second slice, second row")
END BLOCK

! Test 2: real and complex rank 3 arrays
BLOCK
  REAL(DFP) :: rmat(1, 2, 1)
  COMPLEX(DFPC) :: zmat(1, 1, 1)

  rmat(1, 1:2, 1) = [1.5_DFP, 2.5_DFP]
  zmat(1, 1, 1) = CMPLX(1.5, -2.5, KIND=DFPC)
  OPEN (NEWUNIT=u, STATUS="SCRATCH", ACTION="READWRITE")
  CALL Display(val=rmat, msg="r", unitNo=u)
  CALL Display(val=zmat, msg="z", unitNo=u)
  CALL ReadLines(u, lines, n)
  CALL OK(n .EQ. 6, "rank 3: three lines per array")
  CALL OK(lines(3) .EQ. "1.50000  2.50000", "rank 3: real")
  CALL OK(lines(6) .EQ. "1.50000 - 2.50000i", "rank 3: complex")
END BLOCK

! Test 3: an array with no slice writes nothing
BLOCK
  INTEGER(I4B) :: mat(2, 2, 0)

  OPEN (NEWUNIT=u, STATUS="SCRATCH", ACTION="READWRITE")
  CALL Display(val=mat, msg="a", unitNo=u)
  CALL ReadLines(u, lines, n)
  CALL OK(n .EQ. 0, "rank 3: no slice")
END BLOCK

! Test 4: integer rank 4 array, the third index changes first
BLOCK
  INTEGER(I4B) :: mat(1, 2, 2, 2)

  mat = RESHAPE([1, 2, 3, 4, 5, 6, 7, 8], [1, 2, 2, 2])
  OPEN (NEWUNIT=u, STATUS="SCRATCH", ACTION="READWRITE")
  CALL Display(val=mat, msg="a", unitNo=u)
  CALL ReadLines(u, lines, n)
  CALL OK(n .EQ. 12, "rank 4: three lines per slice")
  CALL OK(lines(1) .EQ. "a( :, :, 1, 1 ) =", "rank 4: first message")
  CALL OK(lines(3) .EQ. "1  2", "rank 4: first slice")
  CALL OK(lines(4) .EQ. "a( :, :, 2, 1 ) =", "rank 4: second message")
  CALL OK(lines(6) .EQ. "3  4", "rank 4: second slice")
  CALL OK(lines(7) .EQ. "a( :, :, 1, 2 ) =", "rank 4: third message")
  CALL OK(lines(9) .EQ. "5  6", "rank 4: third slice")
  CALL OK(lines(10) .EQ. "a( :, :, 2, 2 ) =", "rank 4: fourth message")
  CALL OK(lines(12) .EQ. "7  8", "rank 4: fourth slice")
END BLOCK

! Test 5: real and complex rank 4 arrays
BLOCK
  REAL(DFP) :: rmat(1, 2, 1, 1)
  COMPLEX(DFPC) :: zmat(1, 1, 1, 1)

  rmat(1, 1:2, 1, 1) = [1.5_DFP, 2.5_DFP]
  zmat(1, 1, 1, 1) = CMPLX(1.5, 2.5, KIND=DFPC)
  OPEN (NEWUNIT=u, STATUS="SCRATCH", ACTION="READWRITE")
  CALL Display(val=rmat, msg="r", unitNo=u, full=.TRUE.)
  CALL Display(val=zmat, msg="z", unitNo=u, full=.TRUE.)
  CALL ReadLines(u, lines, n)
  CALL OK(n .EQ. 6, "rank 4: three lines per array")
  CALL OK(lines(3) .EQ. "1.50000  2.50000", "rank 4: real")
  CALL OK(lines(6) .EQ. "1.50000 + 2.50000i", "rank 4: complex")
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
