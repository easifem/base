!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Loc_NearestPoint for no points, and for columns with NaN

PROGRAM main
USE, INTRINSIC :: IEEE_ARITHMETIC, ONLY: IEEE_QUIET_NAN
USE, INTRINSIC :: IEEE_ARITHMETIC, ONLY: IEEE_VALUE
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE MiscUtility, ONLY: Loc_NearestPoint
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP) :: a(2, 3), none(2, 0), nan

! Test 1: no points
CALL OK(Loc_NearestPoint(none, [0.0_DFP, 0.0_DFP]) .EQ. 0_I4B, &
        "no points give 0")

nan = IEEE_VALUE(nan, IEEE_QUIET_NAN)

! Test 2: NaN in the first column
a(:, 1) = [nan, 0.0_DFP]
a(:, 2) = [5.0_DFP, 5.0_DFP]
a(:, 3) = [1.0_DFP, 1.0_DFP]
CALL OK(Loc_NearestPoint(a, [0.0_DFP, 0.0_DFP]) .EQ. 3_I4B, &
        "NaN in the first column")

! Test 3: NaN in a middle column
a(:, 1) = [1.0_DFP, 1.0_DFP]
a(:, 2) = [0.0_DFP, nan]
a(:, 3) = [5.0_DFP, 5.0_DFP]
CALL OK(Loc_NearestPoint(a, [0.0_DFP, 0.0_DFP]) .EQ. 1_I4B, &
        "NaN in a middle column")

! Test 4: NaN in all columns
a = nan
CALL OK(Loc_NearestPoint(a, [0.0_DFP, 0.0_DFP]) .EQ. 0_I4B, &
        "NaN in all columns gives 0")
END PROGRAM main
