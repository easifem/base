!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing QuadraturePointNameToId and QuadraturePoint_ToInteger

PROGRAM main
USE BaseType, ONLY: qp => TypeQuadratureOpt
USE QuadraturePoint_Method, ONLY: QuadraturePoint_ToChar
USE QuadraturePoint_Method, ONLY: QuadraturePoint_ToInteger
USE QuadraturePoint_Method, ONLY: QuadraturePointNameToId
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: names in mixed case and upper case
CALL OK(QuadraturePointNameToId("GaussLegendre") .EQ. qp%GaussLegendre, &
        "NameToId: GaussLegendre")
CALL OK(QuadraturePointNameToId("GAUSSLEGENDRELOBATTO") .EQ. &
        qp%GaussLegendreLobatto, "NameToId: upper case")

! Test 2: the generic name QuadraturePoint_ToInteger
CALL OK(QuadraturePoint_ToInteger("GaussChebyshev") .EQ. &
        qp%GaussChebyshev, "ToInteger: GaussChebyshev")

! Test 3: an unknown name gives -1
CALL OK(QuadraturePointNameToId("unknown") .EQ. -1, &
        "NameToId: unknown name")

! Test 4: NameToId undoes ToChar
CALL OK(QuadraturePointNameToId(QuadraturePoint_ToChar( &
        qp%GaussJacobiRadauLeft)) .EQ. qp%GaussJacobiRadauLeft, &
        "NameToId: round trip with ToChar")

END PROGRAM main
