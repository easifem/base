!> author: Vikas Sharma, Ph. D.
! date: 2026-12-30
! summary: Codes of the penalty method names

PROGRAM main
USE BaseType, ONLY: opt => TypeInteriorPenaltyOpt
USE InteriorPenaltyUtility, ONLY: PenaltyNameToInteger
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: the three names
CALL OK(PenaltyNameToInteger("ElementMeasure") .EQ. &
        opt%elementMeasurePenalty, "ElementMeasure")
CALL OK(PenaltyNameToInteger("HP") .EQ. opt%meshSizeOrderPenalty, "HP")
CALL OK(PenaltyNameToInteger("Classical") .EQ. opt%classicalPenalty, &
        "Classical")

! Test 2: the case and trailing blanks do not matter
CALL OK(PenaltyNameToInteger("elementmeasure  ") .EQ. &
        opt%elementMeasurePenalty, "lower case and trailing blanks")

! Test 3: any other name gives unknownMethod
CALL OK(PenaltyNameToInteger("SIPG") .EQ. opt%unknownMethod, "other name")

END PROGRAM main
