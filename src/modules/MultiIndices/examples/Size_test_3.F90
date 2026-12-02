!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Size(obj) for high orders of a tetrahedron
!
! The number of multi-indices is (n + 1) * (n + 2) * (n + 3) / 6. The order
! 12 is the first one where a rounding error can change the result.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE GlobalData, ONLY: I4B
USE MultiIndices_Method, ONLY: MultiIndices
USE MultiIndices_Method, ONLY: Size
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: order 12
BLOCK
  CALL OK(Size(MultiIndices(n=12, d=3)) .EQ. 455, "n=12, d=3")
  CALL OK(Size(MultiIndices(n=12, d=3), upto=math%yes) .EQ. 1820, &
          "upto: n=12, d=3")
END BLOCK

! Test 2: all orders from 0 to 30
BLOCK
  INTEGER(I4B) :: n
  LOGICAL :: isok

  isok = .TRUE.
  DO n = 0, 30
    isok = isok .AND. (Size(MultiIndices(n=n, d=3)) .EQ. &
                       (n + 1) * (n + 2) * (n + 3) / 6)
  END DO
  CALL OK(isok, "n=0 to 30, d=3")
END BLOCK

END PROGRAM main
