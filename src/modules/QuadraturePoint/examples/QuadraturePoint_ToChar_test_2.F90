!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: Testing the upper case names of QuadraturePoint_ToChar and
!   QuadraturePointIdToName

PROGRAM main
USE BaseType, ONLY: qp => TypeQuadratureOpt
USE GlobalData, ONLY: LGT
USE QuadraturePoint_Method, ONLY: QuadraturePointIdToName
USE QuadraturePoint_Method, ONLY: QuadraturePoint_ToChar
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

LOGICAL(LGT), PARAMETER :: yes = .TRUE., no = .FALSE.

! Test 1: ToChar with isUpper
BLOCK
  CHARACTER(:), ALLOCATABLE :: name

  name = QuadraturePoint_ToChar(qp%GaussLegendreLobatto, isUpper=yes)
  CALL OK(name .EQ. "GAUSSLEGENDRELOBATTO", "ToChar: isUpper is true")

  name = QuadraturePoint_ToChar(qp%GaussLegendreLobatto, isUpper=no)
  CALL OK(name .EQ. "GaussLegendreLobatto", "ToChar: isUpper is false")

  name = QuadraturePoint_ToChar(qp%GaussLegendreLobatto)
  CALL OK(name .EQ. "GaussLegendreLobatto", "ToChar: isUpper is absent")
END BLOCK

! Test 2: IdToName with isUpper
BLOCK
  TYPE(String) :: name

  name = QuadraturePointIdToName(qp%GaussLegendreLobatto, isUpper=yes)
  CALL OK(name%chars() .EQ. "GAUSSLEGENDRELOBATTO", &
          "IdToName: isUpper is true")

  name = QuadraturePointIdToName(qp%GaussLegendreLobatto, isUpper=no)
  CALL OK(name%chars() .EQ. "GaussLegendreLobatto", &
          "IdToName: isUpper is false")

  name = QuadraturePointIdToName(qp%GaussLegendreLobatto)
  CALL OK(name%chars() .EQ. "GaussLegendreLobatto", &
          "IdToName: isUpper is absent")
END BLOCK

END PROGRAM main
