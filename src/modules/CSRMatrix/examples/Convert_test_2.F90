!> author: Vikas Sharma, Ph. D.
! date: 2026-12-06
! summary: Convert raw CSR arrays of a rectangular matrix to dense
!
! Description:
!   The 1 by 3 matrix [1 0 2] has a column index larger than the
!   number of rows. Without ncol, mat gets 3 columns. The old code
!   allocated mat(1, 1) and wrote mat(1, 3). With ncol, mat gets the
!   given number of columns: 5 for trailing empty columns, and 2 for
!   the 3 by 2 matrix [1 0; 0 2; 3 4].

PROGRAM main
USE CSRMatrix_Method, ONLY: Convert
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

! Test 1: wide matrix, ncol from JA
BLOCK
  REAL(DFP), ALLOCATABLE :: Bd(:, :)
  CALL Convert(A=[1.0_DFP, 2.0_DFP], IA=[1, 3], JA=[1, 3], mat=Bd)
  CALL OK(ALL(SHAPE(Bd) .EQ. [1, 3]), "wide: shape")
  CALL OK(MAXVAL(ABS(Bd(1, :) - [1.0_DFP, 0.0_DFP, 2.0_DFP])) .LT. tol, &
          "wide: values")
END BLOCK

! Test 2: wide matrix with trailing empty columns
BLOCK
  REAL(DFP), ALLOCATABLE :: Bd(:, :)
  CALL Convert(A=[1.0_DFP, 2.0_DFP], IA=[1, 3], JA=[1, 3], mat=Bd, &
               ncol=5)
  CALL OK(ALL(SHAPE(Bd) .EQ. [1, 5]), "ncol = 5: shape")
  CALL OK(MAXVAL(ABS(Bd(1, :) - [1.0_DFP, 0.0_DFP, 2.0_DFP, 0.0_DFP, &
                                 0.0_DFP])) .LT. tol, "ncol = 5: values")
END BLOCK

! Test 3: tall matrix with ncol
BLOCK
  REAL(DFP), ALLOCATABLE :: Bd(:, :)
  REAL(DFP) :: expected(3, 2)
  expected = RESHAPE([1.0_DFP, 0.0_DFP, 3.0_DFP, &
                      0.0_DFP, 2.0_DFP, 4.0_DFP], [3, 2])
  CALL Convert(A=[1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP], &
               IA=[1, 2, 3, 5], JA=[1, 2, 1, 2], mat=Bd, ncol=2)
  CALL OK(ALL(SHAPE(Bd) .EQ. [3, 2]), "tall: shape")
  CALL OK(MAXVAL(ABS(Bd - expected)) .LT. tol, "tall: values")
END BLOCK

END PROGRAM main
