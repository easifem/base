!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: ToString converts numbers to strings

PROGRAM main
USE Display_Method, ONLY: ToString
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: DFPC
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: integers
BLOCK
  INTEGER(I4B) :: vec(3)

  vec = [1, -2, 30]
  CALL OK(ToString(42_I4B) .EQ. "42", "integer scalar")
  CALL OK(LEN(ToString(42_I4B)) .EQ. 2, "integer scalar: length")
  CALL OK(ToString(vec) .EQ. "1, -2, 30", "integer vector")
  CALL OK(ToString(7_I4B, "I3.3") .EQ. "007", "integer with format")
END BLOCK

! Test 2: reals. The default format drops trailing zeros.
BLOCK
  REAL(DFP) :: vec(2)

  vec = [1.5_DFP, -0.25_DFP]
  CALL OK(ToString(1.5_DFP) .EQ. "1.5", "real scalar")
  CALL OK(ToString(vec) .EQ. "1.5, -0.25", "real vector")
  CALL OK(ToString(1.5_DFP, "F6.2") .EQ. "1.50", "real with format")
  CALL OK(ToString(vec, "F0.3") .EQ. "1.500, -0.250", &
          "real vector with zero width format")
END BLOCK

! Test 3: complex numbers
BLOCK
  COMPLEX(DFPC) :: z

  z = CMPLX(1.5, -2.0, KIND=DFPC)
  CALL OK(ToString(z) .EQ. "1.5 - 2i", "complex scalar")
  CALL OK(ToString(CONJG(z)) .EQ. "1.5 + 2i", "complex conjugate")
END BLOCK

! Test 4: an illegal format gives a message
CALL OK(ToString(1_I4B, "Q") .EQ. "Illegal format", "illegal format")

END PROGRAM main
