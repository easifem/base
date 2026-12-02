!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: Copy a space matrix into a block of a space-time matrix
!
! Description:
!   The space matrix is a 3 x 3 tridiagonal matrix with
!   value(i, j) = 10 * i + j. The space-time matrix has 2 time
!   components, so it has 2 x 2 blocks of size 3 x 3. Each block has
!   the pattern of the space matrix (FMT_DOF). The test copies the
!   space matrix into block (2, 1) with a scale, and into block (1, 2)
!   without a scale (obj_SetToSTMatrix1). The other blocks must stay
!   zero.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: Initiate
USE CSRMatrix_Method, ONLY: SetToSTMatrix
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: ns = 3, nt = 2
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
LOGICAL(LGT), PARAMETER :: smask(ns, ns) = RESHAPE([ &
                           .TRUE., .TRUE., .FALSE., &
                           .TRUE., .TRUE., .TRUE., &
                           .FALSE., .TRUE., .TRUE.], [ns, ns])
!! pattern of the space matrix (tridiagonal)
TYPE(CSRMatrix_) :: space, st
REAL(DFP) :: Ad(ns, ns), Std(ns * nt, ns * nt)
LOGICAL(LGT) :: stmask(ns * nt, ns * nt)

CALL MakeData(Ad, stmask)
CALL InitiateFromMask(space, smask, Ad)
Std = 0.0_DFP
CALL InitiateFromMask(st, stmask, Std)

! Test 1: block (itimecompo = 2, jtimecompo = 1) with a scale
BLOCK
  Std = 0.0_DFP
  Std(ns + 1:2 * ns, 1:ns) = 2.0_DFP * Ad

  CALL SetToSTMatrix(obj=st, VALUE=space, itimecompo=2, jtimecompo=1, &
                     scale=2.0_DFP)
  CALL OK(MaxDiff(st, Std) .LT. tol, &
          "SetToSTMatrix(obj, value, itimecompo, jtimecompo, scale)")
END BLOCK

! Test 2: block (itimecompo = 1, jtimecompo = 2) without a scale; the
! block set in test 1 is kept
BLOCK
  Std(1:ns, ns + 1:2 * ns) = Ad

  CALL SetToSTMatrix(obj=st, VALUE=space, itimecompo=1, jtimecompo=2)
  CALL OK(MaxDiff(st, Std) .LT. tol, &
          "SetToSTMatrix(obj, value, itimecompo, jtimecompo)")
END BLOCK

CALL DEALLOCATE(space)
CALL DEALLOCATE(st)

CONTAINS

! Space matrix: vals(i, j) = 10 * i + j in the pattern smask.
! Pattern of the space-time matrix: smask repeated in every block.
SUBROUTINE MakeData(vals, mask)
  REAL(DFP), INTENT(OUT) :: vals(ns, ns)
  LOGICAL(LGT), INTENT(OUT) :: mask(ns * nt, ns * nt)

  INTEGER(I4B) :: r, c

  DO c = 1, ns
    DO r = 1, ns
      vals(r, c) = MERGE(REAL(10 * r + c, DFP), 0.0_DFP, smask(r, c))
    END DO
  END DO

  DO c = 1, ns * nt
    DO r = 1, ns * nt
      mask(r, c) = smask(MOD(r - 1, ns) + 1, MOD(c - 1, ns) + 1)
    END DO
  END DO
END SUBROUTINE MakeData

! Matrix with the entries of mask in the pattern; values from vals
SUBROUTINE InitiateFromMask(obj, mask, vals)
  TYPE(CSRMatrix_), INTENT(INOUT) :: obj
  LOGICAL(LGT), INTENT(IN) :: mask(:, :)
  REAL(DFP), INTENT(IN) :: vals(:, :)

  REAL(DFP) :: A(SIZE(mask))
  INTEGER(I4B) :: IA(SIZE(mask, 1) + 1), JA(SIZE(mask)), r, c, nnz

  nnz = 0
  IA(1) = 1
  DO r = 1, SIZE(mask, 1)
    DO c = 1, SIZE(mask, 2)
      IF (mask(r, c)) THEN
        nnz = nnz + 1
        A(nnz) = vals(r, c)
        JA(nnz) = c
      END IF
    END DO
    IA(r + 1) = nnz + 1
  END DO
  CALL Initiate(obj=obj, A=A(1:nnz), IA=IA, JA=JA(1:nnz), &
                ncol=SIZE(mask, 2))
END SUBROUTINE InitiateFromMask

! Largest |obj(i, j) - vals(i, j)| over all entries; entries outside
! the pattern count as zero
FUNCTION MaxDiff(obj, vals) RESULT(ans)
  TYPE(CSRMatrix_), INTENT(IN) :: obj
  REAL(DFP), INTENT(IN) :: vals(:, :)
  REAL(DFP) :: ans

  REAL(DFP) :: dense(SIZE(vals, 1), SIZE(vals, 2))
  INTEGER(I4B) :: r, kk

  dense = 0.0_DFP
  DO r = 1, SIZE(vals, 1)
    DO kk = obj%csr%IA(r), obj%csr%IA(r + 1) - 1
      dense(r, obj%csr%JA(kk)) = obj%A(kk)
    END DO
  END DO
  ans = MAXVAL(ABS(dense - vals))
END FUNCTION MaxDiff

END PROGRAM main
