!> author: Vikas Sharma, Ph. D.
! date: 2026-12-30
! summary: Codes of the interior penalty method names

PROGRAM main
USE BaseType, ONLY: opt => TypeInteriorPenaltyOpt
USE InteriorPenaltyUtility, ONLY: MethodNameToInteger
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: the three names
CALL OK(MethodNameToInteger("SIPG") .EQ. opt%sipgMethod, "SIPG")
CALL OK(MethodNameToInteger("IIPG") .EQ. opt%iipgMethod, "IIPG")
CALL OK(MethodNameToInteger("NIPG") .EQ. opt%nipgMethod, "NIPG")

! Test 2: the case and trailing blanks do not matter
CALL OK(MethodNameToInteger("sIpG  ") .EQ. opt%sipgMethod, &
        "mixed case and trailing blanks")

! Test 3: any other name gives unknownMethod
CALL OK(MethodNameToInteger("HP") .EQ. opt%unknownMethod, "other name")

END PROGRAM main
