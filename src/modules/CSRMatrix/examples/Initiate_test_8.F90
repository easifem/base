!> author: Vikas Sharma, Ph. D.
! date: 2026-12-06
! summary: Initiate5 builds the column DOF with ncol nodes
!
! Description:
!   From the symmetric matrix
!     | 1 0 2 |
!     | 0 3 0 |
!     | 2 0 5 |
!   a 1 x 3 block, a 3 x 1 block and a 2 x 2 diagonal block are taken
!   with Initiate(obj, obj2, i1, i2, j1, j2). The row DOF must have one
!   node per row and the column DOF one node per column. A diagonal
!   block keeps the matrix property "SYM" of obj2; the other blocks
!   are "UNSYM". obj starts with "SYM" so that a stale value is seen.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: Initiate
USE CSRMatrix_Method, ONLY: Shape
USE DOF_Method, ONLY: OPERATOR(.tNodes.)
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(CSRMatrix_) :: obj2

CALL Initiate(obj=obj2, A=[1.0_DFP, 2.0_DFP, 3.0_DFP, 2.0_DFP, &
                           5.0_DFP], IA=[1, 3, 4, 6], JA=[1, 3, 2, 1, 3], &
              matrixProp="SYM")

! Test 1: row 1, columns 1:3
BLOCK
  TYPE(CSRMatrix_) :: obj

  obj%matrixProp = "SYM"
  CALL Initiate(obj=obj, obj2=obj2, i1=1, i2=1, j1=1, j2=3)

  CALL OK(ALL(Shape(obj) .EQ. [1, 3]), "Initiate5: shape 1 x 3")
  CALL OK((.tNodes.obj%csr%idof) .EQ. 1, "Initiate5: idof 1 x 3")
  CALL OK((.tNodes.obj%csr%jdof) .EQ. 3, "Initiate5: jdof 1 x 3")
  CALL OK(TRIM(obj%matrixProp) .EQ. "UNSYM", &
          "Initiate5: matrixProp 1 x 3")

  CALL DEALLOCATE(obj)
END BLOCK

! Test 2: rows 1:3, column 3
BLOCK
  TYPE(CSRMatrix_) :: obj

  CALL Initiate(obj=obj, obj2=obj2, i1=1, i2=3, j1=3, j2=3)

  CALL OK(ALL(Shape(obj) .EQ. [3, 1]), "Initiate5: shape 3 x 1")
  CALL OK((.tNodes.obj%csr%idof) .EQ. 3, "Initiate5: idof 3 x 1")
  CALL OK((.tNodes.obj%csr%jdof) .EQ. 1, "Initiate5: jdof 3 x 1")

  CALL DEALLOCATE(obj)
END BLOCK

! Test 3: diagonal block, rows and columns 2:3
BLOCK
  TYPE(CSRMatrix_) :: obj

  CALL Initiate(obj=obj, obj2=obj2, i1=2, i2=3, j1=2, j2=3)

  CALL OK(ALL(Shape(obj) .EQ. [2, 2]), "Initiate5: shape 2 x 2")
  CALL OK((.tNodes.obj%csr%jdof) .EQ. 2, "Initiate5: jdof 2 x 2")
  CALL OK(TRIM(obj%matrixProp) .EQ. "SYM", &
          "Initiate5: diagonal block keeps SYM")

  CALL DEALLOCATE(obj)
END BLOCK

CALL DEALLOCATE(obj2)
END PROGRAM main
