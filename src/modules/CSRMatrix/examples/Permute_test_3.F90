!> author: Vikas Sharma, Ph. D.
! date: 2026-12-06
! summary: Permute, PermuteRow and PermuteColumn with isValues = .FALSE.
!
! Description:
!   A 4 by 4 matrix is permuted with isValues = .FALSE. in every branch
!   of Permute, and with PermuteRow and PermuteColumn. The result must
!   have the permuted pattern, and all its values must be 0. The old
!   code kept the unpermuted copy of the values.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: ASSIGNMENT(=)
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: Initiate
USE CSRMatrix_Method, ONLY: Permute
USE CSRMatrix_Method, ONLY: PermuteColumn
USE CSRMatrix_Method, ONLY: PermuteRow
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 4
REAL(DFP), PARAMETER :: Ad(n, n) = RESHAPE([ &
                        1.0_DFP, 2.0_DFP, 0.0_DFP, 0.0_DFP, &
                        3.0_DFP, 4.0_DFP, 5.0_DFP, 0.0_DFP, &
                        0.0_DFP, 6.0_DFP, 7.0_DFP, 8.0_DFP, &
                        9.0_DFP, 0.0_DFP, 0.0_DFP, 10.0_DFP], &
                        [n, n], ORDER=[2, 1])
!! matrix given row by row
INTEGER(I4B), PARAMETER :: rowPerm(n) = [2, 3, 4, 1]
INTEGER(I4B), PARAMETER :: colPerm(n) = [4, 3, 2, 1]
INTEGER(I4B), PARAMETER :: idPerm(n) = [1, 2, 3, 4]
TYPE(CSRMatrix_) :: mat, matOut

CALL InitiateCSR(mat, Ad)

! Test 1: PermuteRow
matOut = PermuteRow(obj=mat, PERM=rowPerm, isValues=.FALSE._LGT)
CALL Check(matOut, rowPerm, idPerm, "PermuteRow")

! Test 2: PermuteColumn
matOut = PermuteColumn(obj=mat, PERM=colPerm, isValues=.FALSE._LGT)
CALL Check(matOut, idPerm, colPerm, "PermuteColumn")

! Test 3: Permute with rowPERM and colPERM
matOut = Permute(obj=mat, rowPERM=rowPerm, colPERM=colPerm, &
                 isValues=.FALSE._LGT)
CALL Check(matOut, rowPerm, colPerm, "Permute row and col")

! Test 4: Permute with a symmetric rowPERM
matOut = Permute(obj=mat, rowPERM=rowPerm, symPERM=.TRUE._LGT, &
                 isValues=.FALSE._LGT)
CALL Check(matOut, rowPerm, rowPerm, "Permute sym row")

! Test 5: Permute with a symmetric colPERM
matOut = Permute(obj=mat, colPERM=colPerm, symPERM=.TRUE._LGT, &
                 isValues=.FALSE._LGT)
CALL Check(matOut, colPerm, colPerm, "Permute sym col")

! Test 6: Permute with only rowPERM
matOut = Permute(obj=mat, rowPERM=rowPerm, isValues=.FALSE._LGT)
CALL Check(matOut, rowPerm, idPerm, "Permute row")

! Test 7: Permute with no permutation
matOut = Permute(obj=mat, isValues=.FALSE._LGT)
CALL Check(matOut, idPerm, idPerm, "Permute none")

CALL DEALLOCATE(matOut)
CALL DEALLOCATE(mat)

CONTAINS

! Pattern of obj must be the pattern of Ad with (i,j) moved to
! (rp(i), cp(j)); all values of obj must be 0
SUBROUTINE Check(obj, rp, cp, label)
  TYPE(CSRMatrix_), INTENT(IN) :: obj
  INTEGER(I4B), INTENT(IN) :: rp(n), cp(n)
  CHARACTER(*), INTENT(IN) :: label

  LOGICAL :: expected(n, n), found(n, n)
  INTEGER(I4B) :: irow, jcol, pos

  DO irow = 1, n
    DO jcol = 1, n
      expected(rp(irow), cp(jcol)) = Ad(irow, jcol) .NE. 0.0_DFP
    END DO
  END DO

  found = .FALSE.
  DO irow = 1, n
    DO pos = obj%csr%IA(irow), obj%csr%IA(irow + 1) - 1
      found(irow, obj%csr%JA(pos)) = .TRUE.
    END DO
  END DO

  CALL OK(ALL(found .EQV. expected), label//": pattern")
  CALL OK(SIZE(obj%A) .EQ. obj%csr%nnz, label//": SIZE(A)")
  CALL OK(ALL(obj%A .EQ. 0.0_DFP), label//": values are 0")
END SUBROUTINE Check

! CSR matrix with the nonzero entries of a dense matrix
SUBROUTINE InitiateCSR(obj, dense)
  TYPE(CSRMatrix_), INTENT(INOUT) :: obj
  REAL(DFP), INTENT(IN) :: dense(:, :)

  REAL(DFP) :: A(SIZE(dense))
  INTEGER(I4B) :: IA(SIZE(dense, 1) + 1), JA(SIZE(dense)), irow, jcol, nnz

  nnz = 0
  IA(1) = 1
  DO irow = 1, SIZE(dense, 1)
    DO jcol = 1, SIZE(dense, 2)
      IF (dense(irow, jcol) .NE. 0.0_DFP) THEN
        nnz = nnz + 1
        A(nnz) = dense(irow, jcol)
        JA(nnz) = jcol
      END IF
    END DO
    IA(irow + 1) = nnz + 1
  END DO
  CALL Initiate(obj=obj, A=A(1:nnz), IA=IA, JA=JA(1:nnz))
END SUBROUTINE InitiateCSR

END PROGRAM main
