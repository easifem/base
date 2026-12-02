!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: Copy a CSR matrix (Initiate4 and assignment)
!
! Description:
!   Initiate(obj, obj2) and obj = obj2 make a deep copy of obj2: the
!   values, the pattern and matrixProp. A later change of the copy
!   does not change obj2.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: ASSIGNMENT(=)
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: GetNNZ
USE CSRMatrix_Method, ONLY: Initiate
USE CSRMatrix_Method, ONLY: Shape
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(CSRMatrix_) :: obj2

!   | 1 0 0 2 |
!   | 0 3 0 0 |
!   | 0 0 4 0 |
CALL Initiate(obj=obj2, A=[1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP], &
              IA=[1, 3, 4, 5], JA=[1, 4, 2, 3], matrixProp="UNSYM", &
              ncol=4)

! Test 1: Initiate(obj, obj2) copies everything
BLOCK
  TYPE(CSRMatrix_) :: obj

  CALL Initiate(obj=obj, obj2=obj2)

  CALL OK(ALL(Shape(obj) .EQ. [3, 4]), "Initiate4: shape")
  CALL OK(GetNNZ(obj) .EQ. 4, "Initiate4: nnz")
  CALL OK(ALL(obj%A .EQ. obj2%A), "Initiate4: A")
  CALL OK(ALL(obj%csr%IA .EQ. obj2%csr%IA), "Initiate4: IA")
  CALL OK(ALL(obj%csr%JA .EQ. obj2%csr%JA), "Initiate4: JA")
  CALL OK(obj%matrixProp .EQ. obj2%matrixProp, "Initiate4: matrixProp")
  CALL OK(obj%tDimension .EQ. obj2%tDimension, "Initiate4: tDimension")

  ! deep copy: obj2 does not change
  obj%A(1) = 10.0_DFP
  CALL OK(obj2%A(1) .EQ. 1.0_DFP, "Initiate4: deep copy of A")

  CALL DEALLOCATE(obj)
END BLOCK

! Test 2: obj = obj2 gives the same copy
BLOCK
  TYPE(CSRMatrix_) :: obj

  obj = obj2

  CALL OK(ALL(Shape(obj) .EQ. [3, 4]), "Assignment: shape")
  CALL OK(ALL(obj%A .EQ. obj2%A), "Assignment: A")
  CALL OK(ALL(obj%csr%JA .EQ. obj2%csr%JA), "Assignment: JA")

  obj%A(2) = -1.0_DFP
  CALL OK(obj2%A(2) .EQ. 2.0_DFP, "Assignment: deep copy of A")

  CALL DEALLOCATE(obj)
END BLOCK

CALL DEALLOCATE(obj2)
END PROGRAM main
