!> author: Vikas Sharma, Ph. D.
! date: 2026-12-06
! summary: Initiate from A, IA, JA starts from a fresh matrix
!
! Description:
!   A matrix is first created with the property "SYM". Then it is
!   created again from the arrays A, IA and JA (Initiate3) without
!   matrixProp. The old property must not stay: the new matrix has the
!   default property "UNSYM". With matrixProp, the given value is used.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: GetNNZ
USE CSRMatrix_Method, ONLY: Initiate
USE CSRMatrix_Method, ONLY: Shape
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(CSRMatrix_) :: mat

CALL Initiate(obj=mat, ncol=3, nrow=3, matrixProp="SYM")

! Test 1: reuse without matrixProp gives "UNSYM"
BLOCK
  CALL Initiate(obj=mat, A=[1.0_DFP], IA=[1, 2], JA=[1])

  CALL OK(TRIM(mat%matrixProp) .EQ. "UNSYM", &
          "Initiate3: old matrixProp is removed")
  CALL OK(ALL(Shape(mat) .EQ. [1, 1]), "Initiate3: shape 1 x 1")
  CALL OK(GetNNZ(mat) .EQ. 1, "Initiate3: nnz")
  CALL OK(ABS(mat%A(1) - 1.0_DFP) .LT. tol, "Initiate3: A")
END BLOCK

! Test 2: reuse with matrixProp gives the given value
BLOCK
  CALL Initiate(obj=mat, A=[2.0_DFP, 3.0_DFP], IA=[1, 2, 3], JA=[1, 2], &
                matrixProp="SYM")

  CALL OK(TRIM(mat%matrixProp) .EQ. "SYM", &
          "Initiate3: matrixProp is set")
  CALL OK(ALL(Shape(mat) .EQ. [2, 2]), "Initiate3: shape 2 x 2")
END BLOCK

CALL DEALLOCATE(mat)
END PROGRAM main
