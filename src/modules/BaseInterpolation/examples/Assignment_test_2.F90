!> author: Vikas Sharma, Ph. D.
! date: 2026-12-05
! summary: Testing self-assignment obj = obj for BaseInterpolation_

PROGRAM main
USE BaseInterpolation_Method, ONLY: ASSIGNMENT(=)
USE BaseInterpolation_Method, ONLY: BaseInterpolation_FromString
USE BaseInterpolation_Method, ONLY: BaseInterpolation_ToInteger
USE BaseType, ONLY: BaseInterpolation_
USE BaseType, ONLY: HermitInterpolation_
USE BaseType, ONLY: LagrangeInterpolation_
USE BaseType, ONLY: poly => TypePolynomialOpt
USE Test_Method, ONLY: OK
IMPLICIT NONE

CLASS(BaseInterpolation_), ALLOCATABLE :: obj
TYPE(HermitInterpolation_) :: hermit
TYPE(LagrangeInterpolation_) :: lagrange

! Test 1: self-assignment keeps the Hermit type
CALL BaseInterpolation_FromString(obj, "Hermit")
obj = obj
CALL OK(ALLOCATED(obj), "Assignment: obj = obj keeps obj allocated")
CALL OK(SAME_TYPE_AS(obj, hermit), "Assignment: obj = obj, Hermit")
CALL OK(BaseInterpolation_ToInteger(obj) .EQ. poly%hermit, &
        "Assignment: obj = obj, Hermit code")

! Test 2: self-assignment keeps the Lagrange type
CALL BaseInterpolation_FromString(obj, "Lagrange")
obj = obj
CALL OK(SAME_TYPE_AS(obj, lagrange), "Assignment: obj = obj, Lagrange")

DEALLOCATE (obj)
END PROGRAM main
