!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: RemoveDuplicates merges entries stored twice in a row
!
! Description:
!   A 3 by 3 matrix is built from CSR arrays in which (1,1) and (3,3)
!   are stored twice. RemoveDuplicates must keep one entry for each
!   (i,j) and add the values of the duplicates. The number of stored
!   entries (nnz, IA, JA, A) must then be 4.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: ASSIGNMENT(=)
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: Initiate
USE CSRMatrix_Method, ONLY: RemoveDuplicates
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 3
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: expected(n, n) = RESHAPE([ &
                        3.0_DFP, 0.0_DFP, 0.0_DFP, &
                        0.0_DFP, 4.0_DFP, 0.0_DFP, &
                        5.0_DFP, 0.0_DFP, 7.0_DFP], &
                        [n, n], ORDER=[2, 1])
!! matrix after the duplicates are added, given row by row
TYPE(CSRMatrix_) :: mat
REAL(DFP), ALLOCATABLE :: Bd(:, :)

! (1,1) = 1 + 2, (2,2) = 4, (3,1) = 5, (3,3) = 6 + 1
CALL Initiate(obj=mat, &
              A=[1.0_DFP, 2.0_DFP, 4.0_DFP, 5.0_DFP, 6.0_DFP, 1.0_DFP], &
              IA=[1, 3, 4, 7], &
              JA=[1, 1, 2, 1, 3, 3])

CALL RemoveDuplicates(mat)

! Test 1: values of the duplicates are added
BLOCK
  Bd = mat
  CALL OK(MAXVAL(ABS(Bd - expected)) .LT. tol, &
          "RemoveDuplicates: values")
END BLOCK

! Test 2: one entry is left for each (i,j)
BLOCK
  CALL OK(mat%csr%IA(n + 1) - 1 .EQ. 4, "RemoveDuplicates: IA")
  CALL OK(ALL(mat%csr%JA(1:4) .EQ. [1, 2, 1, 3]), &
          "RemoveDuplicates: JA")
END BLOCK

! Test 3: nnz and the array sizes follow the new pattern
BLOCK
  CALL OK(mat%csr%nnz .EQ. 4, "RemoveDuplicates: nnz")
  CALL OK(SIZE(mat%csr%JA) .EQ. 4, "RemoveDuplicates: SIZE(JA)")
  CALL OK(SIZE(mat%A) .EQ. 4, "RemoveDuplicates: SIZE(A)")
END BLOCK

CALL DEALLOCATE(mat)

END PROGRAM main
