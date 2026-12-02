!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing that the constants of TypeQuadratureOpt are distinct
!
! Two point families with the same number cannot be told apart in a
! SELECT CASE.

PROGRAM main
USE BaseType, ONLY: ip => TypeInterpolationOpt
USE BaseType, ONLY: qp => TypeQuadratureOpt
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: the line families are distinct
BLOCK
  INTEGER(I4B) :: line(21)
  line = [qp%Equidistance, qp%Gauss, qp%GaussRadau, qp%GaussRadauLeft, &
          qp%GaussRadauRight, qp%GaussLobatto, qp%GaussLegendre, &
          qp%GaussLegendreLobatto, qp%GaussLegendreRadau, &
          qp%GaussLegendreRadauLeft, qp%GaussLegendreRadauRight, &
          qp%GaussChebyshev, qp%GaussChebyshevRadau, &
          qp%GaussChebyshevRadauLeft, qp%GaussChebyshevRadauRight, &
          qp%GaussChebyshevLobatto, qp%GaussJacobi, qp%GaussJacobiRadau, &
          qp%GaussJacobiRadauLeft, qp%GaussJacobiRadauRight, &
          qp%GaussJacobiLobatto]
  CALL OK(AllDistinct(line), "line families")
END BLOCK

! Test 2: the triangle families differ from the Ultraspherical families
BLOCK
  INTEGER(I4B) :: mixed(12)
  mixed = [qp%GaussUltraSpherical, qp%GaussUltraSphericalRadau, &
           qp%GaussUltraSphericalRadauLeft, &
           qp%GaussUltraSphericalRadauRight, &
           qp%GaussUltraSphericalLobatto, qp%ChenBabuska, qp%Hesthaven, &
           qp%Feket, qp%BlythPozLegendre, qp%BlythPozChebyshev, &
           qp%IsaacLegendre, qp%IsaacChebyshev]
  CALL OK(AllDistinct(mixed), "triangle and Ultraspherical families")
END BLOCK

! Test 3: the default is GaussLegendre
BLOCK
  CALL OK(qp%default .EQ. qp%GaussLegendre, "default")
END BLOCK

! Test 4: TypeInterpolationOpt has the same values
BLOCK
  CALL OK(ip%Equidistance .EQ. qp%Equidistance, "Equidistance")
  CALL OK(ip%GaussLegendreLobatto .EQ. qp%GaussLegendreLobatto, &
          "GaussLegendreLobatto")
END BLOCK

CONTAINS

!> Returns true if all the entries of val are distinct
PURE FUNCTION AllDistinct(val) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: val(:)
  !! values to compare
  LOGICAL :: ans
  !! true if no two entries are equal
  INTEGER(I4B) :: ii
  ans = .TRUE.
  DO ii = 1, SIZE(val) - 1
    IF (ANY(val(ii + 1:) .EQ. val(ii))) ans = .FALSE.
  END DO
END FUNCTION AllDistinct

END PROGRAM main
