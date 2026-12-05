!> author: Vikas Sharma, Ph. D.
! date: 2026-12-05
! summary: The LIP names are distinct quadrature codes

PROGRAM main
USE GlobalData, ONLY: ChebyshevLIP
USE GlobalData, ONLY: EquidistanceLIP
USE GlobalData, ONLY: GaussChebyshev
USE GlobalData, ONLY: GaussLegendreLIP
USE GlobalData, ONLY: GaussLobattoLIP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: ChebyshevLIP is the Gauss-Chebyshev quadrature code
BLOCK
  CALL OK(ChebyshevLIP .EQ. GaussChebyshev, "ChebyshevLIP")
END BLOCK

! Test 2: the four LIP names are distinct
BLOCK
  INTEGER(I4B) :: names(4)
  names = [EquidistanceLIP, GaussLobattoLIP, GaussLegendreLIP, &
           ChebyshevLIP]
  CALL OK(AllDistinct(names), "LIP names are distinct")
END BLOCK

CONTAINS

!> Returns true if all the entries of x are distinct
FUNCTION AllDistinct(x) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: x(:)
  !! values to compare
  LOGICAL :: ans
  !! true if no two entries are equal
  INTEGER(I4B) :: ii

  ans = .TRUE.
  DO ii = 1, SIZE(x)
    IF (COUNT(x .EQ. x(ii)) .NE. 1) ans = .FALSE.
  END DO
END FUNCTION AllDistinct

END PROGRAM main
