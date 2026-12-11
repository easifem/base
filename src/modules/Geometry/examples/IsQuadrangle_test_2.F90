!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: IsQuadrangle knows the quadrangle elements of any order
!
! Description:
!   IsQuadrangle is true for every type that ElementTopology knows as a
!   quadrangle.

PROGRAM main
USE BaseType, ONLY: TypeElemNameOpt
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Quadrangle121
USE GlobalData, ONLY: Quadrangle16b
USE GlobalData, ONLY: Quadrangle20
USE GlobalData, ONLY: Quadrangle25
USE ReferenceElement_Method, ONLY: ElementTopology
USE ReferenceElement_Method, ONLY: IsQuadrangle
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: high order quadrangles
CALL OK(IsQuadrangle(Quadrangle16b), "Quadrangle16b")
CALL OK(IsQuadrangle(Quadrangle20), "Quadrangle20")
CALL OK(IsQuadrangle(Quadrangle25), "Quadrangle25")
CALL OK(IsQuadrangle(Quadrangle121), "Quadrangle121")

! Test 2: IsQuadrangle agrees with ElementTopology
BLOCK
  INTEGER(I4B) :: ii
  LOGICAL :: isok
  isok = .TRUE.
  DO ii = -1, 150
    isok = isok .AND. (IsQuadrangle(ii) .EQV. &
                       ElementTopology(ii) .EQ. TypeElemNameOpt%quadrangle)
  END DO
  CALL OK(isok, "IsQuadrangle agrees with ElementTopology")
END BLOCK

END PROGRAM main
