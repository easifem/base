!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: Shortened matrices, logical arrays and string vectors
!
! It only shows the output of `Display`. It is not a test.

PROGRAM main
USE Display_Method, ONLY: Display
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
IMPLICIT NONE

INTEGER(I4B) :: ii
INTEGER(I4B) :: tall(10, 3), wide(3, 10)
LOGICAL(LGT) :: mask3(2, 2, 2), mask4(2, 2, 2, 2)

tall = RESHAPE([(ii, ii=1, 30)], [10, 3])
wide = RESHAPE([(ii, ii=1, 30)], [3, 10])
mask3 = .TRUE.
mask4 = .FALSE.

PRINT "(/,A)", "## A matrix with 10 rows and 3 columns"
CALL Display(val=tall, msg="tall")

PRINT "(/,A)", "## A matrix with 3 rows and 10 columns"
CALL Display(val=wide, msg="wide")

PRINT "(/,A)", "## A logical rank 3 array"
CALL Display(val=mask3, msg="mask3")

PRINT "(/,A)", "## A logical rank 4 array"
CALL Display(val=mask4, msg="mask4")

PRINT "(/,A)", "## A vector of strings"
CALL Display(val=["ab", "cd"], msg="s")

END PROGRAM main
