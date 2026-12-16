!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: DisplayValue writes values of any rank with its own options

PROGRAM main
USE Display_Method, ONLY: DisplayValue
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B) :: u, n
CHARACTER(120) :: lines(10)

! Test 1: the title only
OPEN (NEWUNIT=u, STATUS="SCRATCH", ACTION="READWRITE")
CALL DisplayValue("title", unit=u)
CALL ReadLines(u, lines, n)
CALL OK(n .EQ. 1, "title: one line")
CALL OK(lines(1) .EQ. "title", "title: text")

! Test 2: a real scalar with digmax and with fmt
OPEN (NEWUNIT=u, STATUS="SCRATCH", ACTION="READWRITE")
CALL DisplayValue("x = ", 1.5_DFP, unit=u)
CALL DisplayValue("x = ", 1.5_DFP, unit=u, digmax=3)
CALL DisplayValue("x = ", 1.5_DFP, unit=u, fmt="F8.3")
CALL ReadLines(u, lines, n)
CALL OK(lines(1) .EQ. "x = 1.50000", "real: default")
CALL OK(lines(2) .EQ. "x = 1.50", "real: digmax")
CALL OK(lines(3) .EQ. "x =    1.500", "real: fmt")

! Test 3: an integer matrix. Each column has its own width.
BLOCK
  INTEGER(I4B) :: mat(2, 2)

  mat = RESHAPE([10, 1, 2, 3], [2, 2])
  OPEN (NEWUNIT=u, STATUS="SCRATCH", ACTION="READWRITE")
  CALL DisplayValue("a = ", mat, unit=u)
  CALL ReadLines(u, lines, n)
  CALL OK(n .EQ. 2, "matrix: two lines")
  CALL OK(lines(1) .EQ. "a = 10  2", "matrix: first row")
  CALL OK(lines(2) .EQ. "     1  3", "matrix: second row")
END BLOCK

! Test 4: an integer vector with zeroas, sep and orient
BLOCK
  INTEGER(I4B) :: vec(3)

  vec = [0, 1, 2]
  OPEN (NEWUNIT=u, STATUS="SCRATCH", ACTION="READWRITE")
  CALL DisplayValue("v = ", vec, unit=u, orient="row", sep=", ", zeroas=".")
  CALL ReadLines(u, lines, n)
  CALL OK(n .EQ. 1, "row vector: one line")
  CALL OK(lines(1) .EQ. "v = ., 1, 2", "row vector: text")
END BLOCK

! Test 5: advance="NO" and a title above the matrix
BLOCK
  INTEGER(I4B) :: vec(2)

  vec = [11, 22]
  OPEN (NEWUNIT=u, STATUS="SCRATCH", ACTION="READWRITE")
  CALL DisplayValue("aa", vec, unit=u, style="underline", advance="NO")
  CALL DisplayValue("bb", vec, unit=u, style="underline", advance="YES")
  CALL ReadLines(u, lines, n)
  CALL OK(n .EQ. 4, "advance: four lines")
  CALL OK(lines(1) .EQ. "aa   bb", "advance: titles")
  CALL OK(lines(2) .EQ. "--   --", "advance: underline")
  CALL OK(lines(4) .EQ. "22   22", "advance: last row")
END BLOCK

CONTAINS

! Reads all lines of u and closes it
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
    IF (n .LE. SIZE(lines)) lines(n) = buffer
  END DO
  CLOSE (u)
END SUBROUTINE ReadLines

END PROGRAM main
