!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: Copy a CSR matrix with hardCopy (Initiate6)
!
! Description:
!   Initiate(obj, obj2, hardCopy) is the same as Initiate(obj, obj2).
!   The value of hardCopy is not used: the copy is always deep.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: GetNNZ
USE CSRMatrix_Method, ONLY: Initiate
USE CSRMatrix_Method, ONLY: Shape
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(CSRMatrix_) :: obj2

CALL Initiate(obj=obj2, A=[1.0_DFP, 2.0_DFP, 3.0_DFP], &
              IA=[1, 2, 3, 4], JA=[1, 2, 3], matrixProp="SYM")

! Test 1: hardCopy = .TRUE.
BLOCK
  TYPE(CSRMatrix_) :: obj

  CALL Initiate(obj=obj, obj2=obj2, hardCopy=.TRUE._LGT)

  CALL OK(ALL(Shape(obj) .EQ. [3, 3]), "Initiate6: shape")
  CALL OK(GetNNZ(obj) .EQ. 3, "Initiate6: nnz")
  CALL OK(ALL(obj%A .EQ. obj2%A), "Initiate6: A")
  CALL OK(ALL(obj%csr%JA .EQ. obj2%csr%JA), "Initiate6: JA")
  CALL OK(TRIM(obj%matrixProp) .EQ. "SYM", "Initiate6: matrixProp")

  CALL DEALLOCATE(obj)
END BLOCK

! Test 2: hardCopy = .FALSE. also makes a deep copy
BLOCK
  TYPE(CSRMatrix_) :: obj

  CALL Initiate(obj=obj, obj2=obj2, hardCopy=.FALSE._LGT)

  CALL OK(ALL(obj%A .EQ. obj2%A), "Initiate6 no hardCopy: A")
  obj%A(1) = 10.0_DFP
  CALL OK(obj2%A(1) .EQ. 1.0_DFP, "Initiate6 no hardCopy: deep copy")

  CALL DEALLOCATE(obj)
END BLOCK

CALL DEALLOCATE(obj2)
END PROGRAM main
