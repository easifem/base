!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: NormType_ToChar(code, isUpper)

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: opt => TypeConvergenceOpt
USE ConvergenceOptUtility, ONLY: NormType_ToChar
USE ConvergenceOptUtility, ONLY: NormType_ToInt
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: default names
BLOCK
  CALL OK(NormType_ToChar(opt%normL1) .EQ. "L1", "default: L1")
  CALL OK(NormType_ToChar(opt%normL2) .EQ. "L2", "default: L2")
  CALL OK(NormType_ToChar(opt%normInfinity) .EQ. "Infinity", &
          "default: Infinity")
END BLOCK

! Test 2: upper case names
BLOCK
  CALL OK(NormType_ToChar(opt%normL1, isUpper=math%yes) .EQ. "L1", &
          "isUpper: L1")
  CALL OK(NormType_ToChar(opt%normL2, isUpper=math%yes) .EQ. "L2", &
          "isUpper: L2")
  CALL OK(NormType_ToChar(opt%normInfinity, isUpper=math%yes) &
          .EQ. "INFINITY", "isUpper: INFINITY")
END BLOCK

! Test 3: round trip through NormType_ToInt
BLOCK
  INTEGER(I4B) :: values(3), ii

  values = [opt%normL1, opt%normL2, opt%normInfinity]
  DO ii = 1, 3
    CALL OK(NormType_ToInt(NormType_ToChar(values(ii))) .EQ. values(ii), &
            "round trip: "//NormType_ToChar(values(ii)))
  END DO
END BLOCK

END PROGRAM main
