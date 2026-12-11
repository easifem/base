!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: IsLine knows the line elements of any order
!
! Description:
!   IsLine is true for Line2 to Line11, the types that ElementTopology
!   knows as lines.

PROGRAM main
USE BaseType, ONLY: TypeElemNameOpt
USE BaseType, ONLY: TypeLineNameOpt
USE GlobalData, ONLY: I4B
USE ReferenceElement_Method, ONLY: ElementTopology
USE ReferenceElement_Method, ONLY: IsLine
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: high order lines
CALL OK(IsLine(TypeLineNameOpt%line7), "Line7")
CALL OK(IsLine(TypeLineNameOpt%line8), "Line8")
CALL OK(IsLine(TypeLineNameOpt%line9), "Line9")
CALL OK(IsLine(TypeLineNameOpt%line10), "Line10")
CALL OK(IsLine(TypeLineNameOpt%line11), "Line11")

! Test 2: IsLine agrees with ElementTopology
BLOCK
  INTEGER(I4B) :: ii
  LOGICAL :: isok
  isok = .TRUE.
  DO ii = -1, 150
    isok = isok .AND. &
           (IsLine(ii) .EQV. ElementTopology(ii) .EQ. TypeElemNameOpt%line)
  END DO
  CALL OK(isok, "IsLine agrees with ElementTopology")
END BLOCK

END PROGRAM main
