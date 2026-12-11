!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: IsTriangle knows the triangle elements of any order
!
! Description:
!   IsTriangle is true for every type that ElementTopology knows as a
!   triangle.

PROGRAM main
USE BaseType, ONLY: TypeElemNameOpt
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Triangle18
USE GlobalData, ONLY: Triangle21b
USE GlobalData, ONLY: Triangle28
USE GlobalData, ONLY: Triangle66
USE ReferenceElement_Method, ONLY: ElementTopology
USE ReferenceElement_Method, ONLY: IsTriangle
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: high order triangles
CALL OK(IsTriangle(Triangle18), "Triangle18")
CALL OK(IsTriangle(Triangle21b), "Triangle21b")
CALL OK(IsTriangle(Triangle28), "Triangle28")
CALL OK(IsTriangle(Triangle66), "Triangle66")

! Test 2: IsTriangle agrees with ElementTopology
BLOCK
  INTEGER(I4B) :: ii
  LOGICAL :: isok
  isok = .TRUE.
  DO ii = -1, 150
    isok = isok .AND. (IsTriangle(ii) .EQV. &
                       ElementTopology(ii) .EQ. TypeElemNameOpt%triangle)
  END DO
  CALL OK(isok, "IsTriangle agrees with ElementTopology")
END BLOCK

END PROGRAM main
