!> author: Vikas Sharma, Ph. D.
! date: 2026-12-24
! summary: Testing GetXiDimension, the number of coordinates of a point

PROGRAM main
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: TypeElemNameOpt
USE BaseType, ONLY: TypeQuadratureOpt
USE GlobalData, ONLY: I4B
USE QuadraturePoint_Method, ONLY: DEALLOCATE
USE QuadraturePoint_Method, ONLY: GetXiDimension
USE QuadraturePoint_Method, ONLY: Initiate
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: elems(3) = &
  [TypeElemNameOpt%line, TypeElemNameOpt%triangle, &
   TypeElemNameOpt%hexahedron]
CHARACTER(6), PARAMETER :: domains(3) = ["BIUNIT", "UNIT  ", "BIUNIT"]
TYPE(QuadraturePoint_) :: obj
INTEGER(I4B) :: ii

! Test 1: an empty object
CALL OK(GetXiDimension(obj) .EQ. 0_I4B, "empty object")

! Test 2: a line, a triangle and a hexahedron
DO ii = 1, SIZE(elems)
  CALL Initiate(obj=obj, elemType=elems(ii), domainName=TRIM(domains(ii)), &
                order=2_I4B, quadratureType=TypeQuadratureOpt%GaussLegendre)
  CALL OK(GetXiDimension(obj) .EQ. ii, "element")
END DO

! Test 3: size given by the caller
CALL Initiate(obj=obj, tXi=2_I4B, tpoints=7_I4B)
CALL OK(GetXiDimension(obj) .EQ. 2_I4B, "given size")

! Test 4: after DEALLOCATE
CALL DEALLOCATE (obj)
CALL OK(GetXiDimension(obj) .EQ. 0_I4B, "after DEALLOCATE")

END PROGRAM main
