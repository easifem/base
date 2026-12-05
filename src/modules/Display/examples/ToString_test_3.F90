!> author: Vikas Sharma, Ph. D.
! date: 2026-12-05
! summary: ToString of complex numbers with a zero width format

PROGRAM main
USE Display_Method, ONLY: ToString
USE GlobalData, ONLY: DFPC
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: real part much larger than imaginary part
BLOCK
  COMPLEX(DFPC) :: z

  z = CMPLX(100000.0, 1.0, KIND=DFPC)
  CALL OK(ToString(z, "F0.2") .EQ. "100000.00 + 1.00i", &
          "large real part")
END BLOCK

! Test 2: imaginary part much larger than real part, negative
BLOCK
  COMPLEX(DFPC) :: z

  z = CMPLX(1.0, -100000.0, KIND=DFPC)
  CALL OK(ToString(z, "F0.2") .EQ. "1.00 - 100000.00i", &
          "large negative imaginary part")
END BLOCK

! Test 3: complex vector with mixed magnitudes
BLOCK
  COMPLEX(DFPC) :: vec(2)

  vec(1) = CMPLX(2.5, 0.5, KIND=DFPC)
  vec(2) = CMPLX(-0.5, 2000.0, KIND=DFPC)
  CALL OK(ToString(vec, "F0.1") .EQ. "2.5 + 0.5i, -0.5 + 2000.0i", &
          "complex vector")
END BLOCK

END PROGRAM main
