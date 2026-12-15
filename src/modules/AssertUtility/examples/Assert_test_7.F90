!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing Assert with the shape of an array, all checks pass

PROGRAM main
USE AssertUtility, ONLY: Assert
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Assert stops the program in Debug mode when a check fails, so each
! OK line is reached only if the check passed.

! Test 1: rank 2 array
BLOCK
  REAL(DFP) :: mat(4, 3)
  CALL Assert(mat=mat, s=[4, 3], msg="shape is not [4,3]", &
              file=__FILE__, line=__LINE__, routine="main()")
  CALL OK(.TRUE., "Assert(mat, s) rank 2")

  CALL Assert(mat=mat(1:2, :), s=[2, 3], msg="shape is not [2,3]", &
              file=__FILE__, line=__LINE__, routine="main()")
  CALL OK(.TRUE., "Assert(mat, s) rank 2 array section")
END BLOCK

! Test 2: rank 2 array with zero columns
BLOCK
  REAL(DFP), ALLOCATABLE :: mat(:, :)
  ALLOCATE (mat(4, 0))
  CALL Assert(mat=mat, s=[4, 0], msg="shape is not [4,0]", &
              file=__FILE__, line=__LINE__, routine="main()")
  CALL OK(.TRUE., "Assert(mat, s) rank 2 zero columns")
  DEALLOCATE (mat)
END BLOCK

! Test 3: rank 3 array
BLOCK
  REAL(DFP) :: mat(4, 3, 2)
  CALL Assert(mat=mat, s=[4, 3, 2], msg="shape is not [4,3,2]", &
              file=__FILE__, line=__LINE__, routine="main()")
  CALL OK(.TRUE., "Assert(mat, s) rank 3")
END BLOCK

! Test 4: rank 4 array
BLOCK
  REAL(DFP) :: mat(4, 3, 2, 5)
  CALL Assert(mat=mat, s=[4, 3, 2, 5], msg="shape is not [4,3,2,5]", &
              file=__FILE__, line=__LINE__, routine="main()")
  CALL OK(.TRUE., "Assert(mat, s) rank 4")
END BLOCK

END PROGRAM main
