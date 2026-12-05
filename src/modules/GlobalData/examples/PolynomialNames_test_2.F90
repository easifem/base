!> author: Vikas Sharma, Ph. D.
! date: 2026-12-05
! summary: Triangle node codes differ from the other quadrature codes
!
! A code that names two point families cannot be told apart in a
! SELECT CASE.

PROGRAM main
USE GlobalData, ONLY: BlythPozChebyshev
USE GlobalData, ONLY: BlythPozChebyshevQP
USE GlobalData, ONLY: BlythPozLegendre
USE GlobalData, ONLY: BlythPozLegendreQP
USE GlobalData, ONLY: ChenBabuska
USE GlobalData, ONLY: ChenBabuskaQP
USE GlobalData, ONLY: Feket
USE GlobalData, ONLY: FeketQP
USE GlobalData, ONLY: GaussUltraspherical
USE GlobalData, ONLY: GaussUltrasphericalLobatto
USE GlobalData, ONLY: GaussUltrasphericalRadau
USE GlobalData, ONLY: GaussUltrasphericalRadauLeft
USE GlobalData, ONLY: GaussUltrasphericalRadauRight
USE GlobalData, ONLY: Hesthaven
USE GlobalData, ONLY: HesthavenQP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: IsaacChebyshev
USE GlobalData, ONLY: IsaacChebyshevQP
USE GlobalData, ONLY: IsaacLegendre
USE GlobalData, ONLY: IsaacLegendreQP
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: the triangle codes differ from the Ultraspherical codes
BLOCK
  INTEGER(I4B) :: names(12)
  names = [GaussUltraspherical, GaussUltrasphericalRadau, &
           GaussUltrasphericalRadauLeft, GaussUltrasphericalRadauRight, &
           GaussUltrasphericalLobatto, ChenBabuska, Hesthaven, Feket, &
           BlythPozLegendre, BlythPozChebyshev, IsaacLegendre, &
           IsaacChebyshev]
  CALL OK(AllDistinct(names), "triangle and Ultraspherical codes")
END BLOCK

! Test 2: the triangle codes are 27 to 33
BLOCK
  INTEGER(I4B) :: names(7)
  names = [ChenBabuska, Hesthaven, Feket, BlythPozLegendre, &
           BlythPozChebyshev, IsaacLegendre, IsaacChebyshev]
  CALL OK(ALL(names .EQ. [27, 28, 29, 30, 31, 32, 33]), &
          "triangle codes are 27 to 33")
END BLOCK

! Test 3: the QP names are aliases of the triangle names
BLOCK
  CALL OK(ChenBabuskaQP .EQ. ChenBabuska, "ChenBabuskaQP")
  CALL OK(HesthavenQP .EQ. Hesthaven, "HesthavenQP")
  CALL OK(FeketQP .EQ. Feket, "FeketQP")
  CALL OK(BlythPozLegendreQP .EQ. BlythPozLegendre, "BlythPozLegendreQP")
  CALL OK(BlythPozChebyshevQP .EQ. BlythPozChebyshev, &
          "BlythPozChebyshevQP")
  CALL OK(IsaacLegendreQP .EQ. IsaacLegendre, "IsaacLegendreQP")
  CALL OK(IsaacChebyshevQP .EQ. IsaacChebyshev, "IsaacChebyshevQP")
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
