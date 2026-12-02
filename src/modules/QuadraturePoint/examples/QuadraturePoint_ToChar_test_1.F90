!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing QuadraturePoint_ToChar and QuadraturePointIdToName

PROGRAM main
USE BaseType, ONLY: qp => TypeQuadratureOpt
USE QuadraturePoint_Method, ONLY: QuadraturePointIdToName
USE QuadraturePoint_Method, ONLY: QuadraturePoint_ToChar
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: ToChar gives the name in mixed case
CALL OK(QuadraturePoint_ToChar(qp%GaussLegendre) .EQ. "GaussLegendre", &
        "ToChar: GaussLegendre")
CALL OK(QuadraturePoint_ToChar(qp%GaussLegendreLobatto) .EQ. &
        "GaussLegendreLobatto", "ToChar: GaussLegendreLobatto")

! Test 2: ToChar with isUpper gives the name in upper case
CALL OK(QuadraturePoint_ToChar(qp%GaussLegendre, isUpper=.TRUE.) .EQ. &
        "GAUSSLEGENDRE", "ToChar: isUpper is true")
CALL OK(QuadraturePoint_ToChar(qp%GaussLegendre, isUpper=.FALSE.) .EQ. &
        "GaussLegendre", "ToChar: isUpper is false")

! Test 3: IdToName gives the same name as a String
BLOCK
  TYPE(String) :: name

  name = QuadraturePointIdToName(qp%GaussChebyshev)
  CALL OK(name%chars() .EQ. "GaussChebyshev", "IdToName: GaussChebyshev")

  name = QuadraturePointIdToName(qp%GaussChebyshev, isUpper=.TRUE.)
  CALL OK(name%chars() .EQ. "GAUSSCHEBYSHEV", "IdToName: isUpper is true")
END BLOCK

END PROGRAM main
