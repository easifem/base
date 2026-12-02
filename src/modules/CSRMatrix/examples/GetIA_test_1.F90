!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: GetIA, GetJA, GetColNumber, GetColIndex, .StartColumn.
! and .EndColumn. of a CSR matrix
!
! Description:
!   A 4 by 4 tridiagonal-like matrix is built from IA, JA and A.
!   The routines read the row pointers (IA) and the column indices
!   (JA) of the matrix.
!
!   | 11 12  .  . |
!   | 21 22 23  . |
!   |  . 32 33 34 |
!   |  .  . 43 44 |
!
!   IA = [1, 3, 6, 9, 11]
!   JA = [1, 2, 1, 2, 3, 2, 3, 4, 3, 4]

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: GetColIndex
USE CSRMatrix_Method, ONLY: GetColNumber
USE CSRMatrix_Method, ONLY: GetIA
USE CSRMatrix_Method, ONLY: GetJA
USE CSRMatrix_Method, ONLY: Initiate
USE CSRMatrix_Method, ONLY: OPERATOR(.EndColumn.)
USE CSRMatrix_Method, ONLY: OPERATOR(.StartColumn.)
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(CSRMatrix_) :: mat
INTEGER(I4B), PARAMETER :: IA(5) = [1, 3, 6, 9, 11]
INTEGER(I4B), PARAMETER :: JA(10) = [1, 2, 1, 2, 3, 2, 3, 4, 3, 4]
REAL(DFP), PARAMETER :: A(10) = REAL([11, 12, 21, 22, 23, 32, 33, 34, &
                                      43, 44], DFP)

CALL Initiate(obj=mat, A=A, IA=IA, JA=JA)

! Test 1: GetIA returns IA(irow), also for irow = nrow + 1
BLOCK
  CALL OK(GetIA(mat, 1) .EQ. 1, "GetIA: first row")
  CALL OK(GetIA(mat, 3) .EQ. 6, "GetIA: third row")
  CALL OK(GetIA(mat, 5) .EQ. 11, "GetIA: nrow + 1")
END BLOCK

! Test 2: GetJA returns JA(indx)
BLOCK
  CALL OK(GetJA(mat, 1) .EQ. 1, "GetJA: first entry")
  CALL OK(GetJA(mat, 5) .EQ. 3, "GetJA: fifth entry")
  CALL OK(GetJA(mat, 10) .EQ. 4, "GetJA: last entry")
END BLOCK

! Test 3: GetColNumber returns the column of entry indx
BLOCK
  CALL OK(GetColNumber(mat, 4) .EQ. 2, "GetColNumber: entry 4")
  CALL OK(GetColNumber(mat, 8) .EQ. 4, "GetColNumber: entry 8")
END BLOCK

! Test 4: GetColIndex returns the first and last entry of a row
BLOCK
  INTEGER(I4B) :: indx(2)

  indx = GetColIndex(mat, 2)
  CALL OK(ALL(indx .EQ. [3, 5]), "GetColIndex: row 2")

  indx = GetColIndex(mat, 4)
  CALL OK(ALL(indx .EQ. [9, 10]), "GetColIndex: row 4")
END BLOCK

! Test 5: .StartColumn. and .EndColumn. agree with GetColIndex
BLOCK
  CALL OK((mat.StartColumn.3) .EQ. 6, ".StartColumn.: row 3")
  CALL OK((mat.EndColumn.3) .EQ. 8, ".EndColumn.: row 3")
  CALL OK((mat.StartColumn.1) .EQ. GetIA(mat, 1), &
          ".StartColumn. equals GetIA")
  CALL OK((mat.EndColumn.1) .EQ. GetIA(mat, 2) - 1, &
          ".EndColumn. equals GetIA(irow + 1) - 1")
END BLOCK

CALL DEALLOCATE(mat)

END PROGRAM main
