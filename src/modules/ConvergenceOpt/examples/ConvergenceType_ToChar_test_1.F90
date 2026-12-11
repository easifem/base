!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: ConvergenceType_ToChar(code, isUpper)

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: opt => TypeConvergenceOpt
USE ConvergenceOptUtility, ONLY: ConvergenceType_ToChar
USE ConvergenceOptUtility, ONLY: ConvergenceType_ToInt
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: default names
BLOCK
  CALL OK(ConvergenceType_ToChar(opt%relative) .EQ. "Relative", &
          "default: Relative")
  CALL OK(ConvergenceType_ToChar(opt%absolute) .EQ. "Absolute", &
          "default: Absolute")
  CALL OK(ConvergenceType_ToChar(opt%both) .EQ. "Both", "default: Both")
END BLOCK

! Test 2: upper case names
BLOCK
  CALL OK(ConvergenceType_ToChar(opt%relative, isUpper=math%yes) &
          .EQ. "RELATIVE", "isUpper: RELATIVE")
  CALL OK(ConvergenceType_ToChar(opt%absolute, isUpper=math%yes) &
          .EQ. "ABSOLUTE", "isUpper: ABSOLUTE")
  CALL OK(ConvergenceType_ToChar(opt%both, isUpper=math%yes) &
          .EQ. "BOTH", "isUpper: BOTH")
END BLOCK

! Test 3: isUpper is false
BLOCK
  CALL OK(ConvergenceType_ToChar(opt%relative, isUpper=math%no) &
          .EQ. "Relative", "isUpper is false: Relative")
END BLOCK

! Test 4: round trip through ConvergenceType_ToInt
BLOCK
  INTEGER(I4B) :: values(3), ii

  values = [opt%relative, opt%absolute, opt%both]
  DO ii = 1, 3
    CALL OK(ConvergenceType_ToInt(ConvergenceType_ToChar(values(ii))) &
            .EQ. values(ii), &
            "round trip: "//ConvergenceType_ToChar(values(ii)))
  END DO
END BLOCK

END PROGRAM main
