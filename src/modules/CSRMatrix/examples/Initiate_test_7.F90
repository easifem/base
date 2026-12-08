!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: Initiate a CSR matrix as the sum of two matrices (Initiate7)
!
! Description:
!   Initiate(obj, obj1, obj2, scale, isSorted) makes obj = obj1 +
!   scale * obj2. With
!     obj1 = | 1 0 2 |   obj2 = | 0 1 0 |   scale = 2
!            | 0 3 0 |          | 0 2 0 |
!            | 4 0 5 |          | 1 0 0 |
!   the sum is
!     obj  = | 1 2 2 |
!            | 0 7 0 |
!            | 6 0 5 |
!   with 6 stored entries. Both the unsorted and the sorted versions
!   are checked.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: GetNNZ
USE CSRMatrix_Method, ONLY: Initiate
USE CSRMatrix_Method, ONLY: Shape
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: expected(3, 3) = RESHAPE([ &
                        1.0_DFP, 0.0_DFP, 6.0_DFP, &
                        2.0_DFP, 7.0_DFP, 0.0_DFP, &
                        2.0_DFP, 0.0_DFP, 5.0_DFP], [3, 3])
!! expected sum, given column by column
TYPE(CSRMatrix_) :: obj1, obj2

CALL Initiate(obj=obj1, A=[1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP, &
                           5.0_DFP], IA=[1, 3, 4, 6], JA=[1, 3, 2, 1, 3])
CALL Initiate(obj=obj2, A=[1.0_DFP, 2.0_DFP, 1.0_DFP], &
              IA=[1, 2, 3, 4], JA=[2, 2, 1])

! Test 1: isSorted is absent, the unsorted algorithm is used
BLOCK
  TYPE(CSRMatrix_) :: obj
  REAL(DFP) :: dense(3, 3)

  CALL Initiate(obj=obj, obj1=obj1, obj2=obj2, scale=2.0_DFP)
  CALL ToDense(obj, dense)

  CALL OK(ALL(Shape(obj) .EQ. [3, 3]), "Initiate7 unsorted: shape")
  CALL OK(GetNNZ(obj) .EQ. 6, "Initiate7 unsorted: nnz")
  CALL OK(ALL(obj%csr%IA .EQ. [1, 4, 5, 7]), "Initiate7 unsorted: IA")
  CALL OK(MAXVAL(ABS(dense - expected)) .LT. tol, &
          "Initiate7 unsorted: obj1 + 2 obj2")

  CALL DEALLOCATE(obj)
END BLOCK

! Test 2: isSorted = .TRUE., columns of obj1 and obj2 are in order
BLOCK
  TYPE(CSRMatrix_) :: obj
  REAL(DFP) :: dense(3, 3)

  CALL Initiate(obj=obj, obj1=obj1, obj2=obj2, scale=2.0_DFP, &
                isSorted=.TRUE._LGT)
  CALL ToDense(obj, dense)

  CALL OK(GetNNZ(obj) .EQ. 6, "Initiate7 sorted: nnz")
  CALL OK(ALL(obj%csr%IA .EQ. [1, 4, 5, 7]), "Initiate7 sorted: IA")
  CALL OK(ALL(obj%csr%JA .EQ. [1, 2, 3, 2, 1, 3]), &
          "Initiate7 sorted: JA in order")
  CALL OK(MAXVAL(ABS(dense - expected)) .LT. tol, &
          "Initiate7 sorted: obj1 + 2 obj2")

  CALL DEALLOCATE(obj)
END BLOCK

CALL DEALLOCATE(obj1)
CALL DEALLOCATE(obj2)

CONTAINS

! Dense copy of a CSR matrix
SUBROUTINE ToDense(mat, dense)
  TYPE(CSRMatrix_), INTENT(IN) :: mat
  REAL(DFP), INTENT(OUT) :: dense(:, :)

  INTEGER(I4B) :: ii, kk

  dense = 0.0_DFP
  DO ii = 1, SIZE(dense, 1)
    DO kk = mat%csr%IA(ii), mat%csr%IA(ii + 1) - 1
      dense(ii, mat%csr%JA(kk)) = mat%A(kk)
    END DO
  END DO
END SUBROUTINE ToDense

END PROGRAM main
