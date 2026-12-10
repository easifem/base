!> author: Vikas Sharma, Ph. D.
! date: 2026-12-10
! summary: Testing the volume of a prism from its reference element

PROGRAM main
USE BaseType, ONLY: ReferencePrism_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE ReferencePrism_Method, ONLY: Initiate
USE ReferencePrism_Method, ONLY: Measure_Simplex_Prism
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(ReferencePrism_) :: refelem
REAL(DFP) :: xij(3, 6), ans

xij = RESHAPE(REAL([0, 0, 0, 1, 0, 0, 0, 1, 0, &
                    0, 0, 1, 1, 0, 1, 0, 1, 1], DFP), [3, 6])
CALL Initiate(obj=refelem, nsd=3_I4B, xij=xij)

! Test 1: the unit prism has volume 1/2
ans = Measure_Simplex_Prism(refelem, xij)
CALL OK(ABS(ans - 0.5_DFP) .LT. tol, "unit prism volume is 0.5")

! Test 2: a prism stretched by 2, 3 and 4 has volume 12
xij(1, :) = 2.0_DFP * xij(1, :)
xij(2, :) = 3.0_DFP * xij(2, :)
xij(3, :) = 4.0_DFP * xij(3, :)
ans = Measure_Simplex_Prism(refelem, xij)
CALL OK(ABS(ans - 12.0_DFP) .LT. tol, "stretched prism volume is 12")

END PROGRAM main
