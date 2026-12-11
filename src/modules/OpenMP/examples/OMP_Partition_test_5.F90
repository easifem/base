!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: Testing OMP_Partition when the rank and thread count do not match
!
! The rank must be between 0 and the number of threads minus one. For any
! other rank, `OMP_Partition` prints an error and returns an empty range.
! The error messages in the output of this test are expected.

PROGRAM main
USE BaseType, ONLY: OMP
USE GlobalData, ONLY: I4B
USE OpenMP_Method, ONLY: OMP_Finalize
USE OpenMP_Method, ONLY: OMP_Partition
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: empty(4) = [1, 0, 1, 0]
INTEGER(I4B) :: part(4)

! Test 1: the rank is greater than the number of threads
BLOCK
  OMP%RANK = 3
  part = OMP_Partition(10_I4B, 2_I4B)
  CALL OK(ALL(part .EQ. empty), "OMP_Partition: rank 3 of 2 threads")
END BLOCK

! Test 2: the rank is equal to the number of threads
BLOCK
  OMP%RANK = 2
  part = OMP_Partition(10_I4B, 2_I4B)
  CALL OK(ALL(part .EQ. empty), "OMP_Partition: rank 2 of 2 threads")
END BLOCK

! Test 3: the last valid rank still gets its part
BLOCK
  OMP%RANK = 1
  part = OMP_Partition(10_I4B, 2_I4B)
  CALL OK(ALL(part .EQ. [6, 10, 1, 5]), "OMP_Partition: rank 1 of 2 threads")
END BLOCK

! Test 4: the number of threads is zero or negative
BLOCK
  OMP%RANK = 0
  part = OMP_Partition(10_I4B, 0_I4B)
  CALL OK(ALL(part .EQ. empty), "OMP_Partition: zero threads")
  part = OMP_Partition(10_I4B, -1_I4B)
  CALL OK(ALL(part .EQ. empty), "OMP_Partition: negative thread count")
END BLOCK

CALL OMP_Finalize()
END PROGRAM main
