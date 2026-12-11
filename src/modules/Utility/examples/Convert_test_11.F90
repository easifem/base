!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Convert_ of an empty rank-6 array sets dim1 to dim4

PROGRAM main
USE ConvertUtility, ONLY: Convert_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP) :: to(4, 12, 1, 2)
INTEGER(I4B) :: dim1, dim2, dim3, dim4

! Test 1: the fifth dimension of from is empty
BLOCK
  REAL(DFP) :: from(2, 3, 2, 4, 0, 2)

  from = 0.0_DFP
  to = 1.0_DFP
  dim1 = -1
  dim2 = -1
  CALL Convert_(from=from, to=to, dim1=dim1, dim2=dim2, dim3=dim3, &
                dim4=dim4)
  CALL OK(dim1 .EQ. 4, "dim 5 empty: dim1")
  CALL OK(dim2 .EQ. 12, "dim 5 empty: dim2")
  CALL OK(dim3 .EQ. 0, "dim 5 empty: dim3")
  CALL OK(dim4 .EQ. 2, "dim 5 empty: dim4")
  CALL OK(ALL(ABS(to - 1.0_DFP) .LT. 1.0E-10_DFP), &
          "dim 5 empty: to is unchanged")
END BLOCK

! Test 2: the sixth dimension of from is empty
BLOCK
  REAL(DFP) :: from(2, 3, 2, 4, 1, 0)

  from = 0.0_DFP
  dim1 = -1
  dim2 = -1
  CALL Convert_(from=from, to=to, dim1=dim1, dim2=dim2, dim3=dim3, &
                dim4=dim4)
  CALL OK(dim1 .EQ. 4, "dim 6 empty: dim1")
  CALL OK(dim2 .EQ. 12, "dim 6 empty: dim2")
  CALL OK(dim3 .EQ. 1, "dim 6 empty: dim3")
  CALL OK(dim4 .EQ. 0, "dim 6 empty: dim4")
END BLOCK

END PROGRAM main
