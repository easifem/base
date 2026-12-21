!> author: Vikas Sharma, Ph. D.
! date: 2026-12-08
! summary: SymSchurLargestEigenVal, info output and size checks
!
! Description:
!   Regression test for easifem/base#989. The optional argument info
!   tells the caller whether the result is valid. Sizes that ARPACK
!   does not accept give a negative info and a message on stderr.
!   The old code had no info argument, so this program did not compile.
!
!   A = diag(1, 2, -4, 5, 8, 10) is 6 x 6. B5 is 6 x 5 with
!   B5(i, i) = [1, 2, 6, 5, 6], so S = diag(1, 2, -9, 5, 4.5).
!   B1 is 6 x 1 with B1(1, 1) = 1, so S = [1] has size n = 1.
!
!   - Test 1: valid call, info = 0 and the eigenvalue is 5.
!   - Test 2: n = 1, info = -2 and the result is 0.
!   - Test 3: NCV = 1, info = -3 and the result is 0.
!   - Test 4: nev = 2, valid call, info = 0.
!   - Test 5: nev = n = 5, info = -2 and the results are 0.
!   - Test 6: nev = 2 and NCV = 2, info = -3.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: Initiate
USE CSRMatrix_Method, ONLY: LinSolve
USE CSRMatrix_Method, ONLY: SymSchurLargestEigenVal
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 6, m = 5
REAL(DFP), PARAMETER :: tol = 1.0E-8_DFP
REAL(DFP), PARAMETER :: aDiag(n) = REAL([1, 2, -4, 5, 8, 10], DFP)
!! diagonal of A
REAL(DFP), PARAMETER :: bDiag(m) = REAL([1, 2, 6, 5, 6], DFP)
!! B5(i, i), the other entries of B5 are zero

TYPE(CSRMatrix_) :: matA, matB5, matB1

CALL InitiateDiag(matA, aDiag, n, n)
CALL InitiateDiag(matB5, bDiag, n, m)
CALL InitiateDiag(matB1, [1.0_DFP], n, 1)
CALL Factor(matA)

! Test 1: valid call, info = 0
BLOCK
  REAL(DFP) :: ans
  INTEGER(I4B) :: info

  ans = SymSchurLargestEigenVal(A=matA, B=matB5, info=info)
  CALL OK(info .EQ. 0, "one value: info = 0")
  CALL OK(ABS(ans - 5.0_DFP) .LT. tol, "one value: ans = 5")
END BLOCK

! Test 2: B has one column, the solver needs n >= 2
BLOCK
  REAL(DFP) :: ans
  INTEGER(I4B) :: info

  ans = SymSchurLargestEigenVal(A=matA, B=matB1, info=info)
  CALL OK(info .EQ. -2, "n = 1: info = -2")
  CALL OK(ans .EQ. 0.0_DFP, "n = 1: ans = 0")
END BLOCK

! Test 3: NCV = 1 is not larger than nev = 1
BLOCK
  REAL(DFP) :: ans
  INTEGER(I4B) :: info

  ans = SymSchurLargestEigenVal(A=matA, B=matB5, NCV=1, info=info)
  CALL OK(info .EQ. -3, "NCV = 1: info = -3")
  CALL OK(ans .EQ. 0.0_DFP, "NCV = 1: ans = 0")
END BLOCK

! Test 4: two values, valid call, info = 0
BLOCK
  REAL(DFP) :: ans(2)
  INTEGER(I4B) :: info

  ans = SymSchurLargestEigenVal(A=matA, B=matB5, nev=2, info=info)
  CALL OK(info .EQ. 0, "nev = 2: info = 0")
  CALL OK(ABS(MINVAL(ans) - 4.5_DFP) .LT. tol .AND. &
          ABS(MAXVAL(ans) - 5.0_DFP) .LT. tol, "nev = 2: 4.5 and 5")
END BLOCK

! Test 5: nev = n is not accepted
BLOCK
  REAL(DFP) :: ans(m)
  INTEGER(I4B) :: info

  ans = SymSchurLargestEigenVal(A=matA, B=matB5, nev=m, info=info)
  CALL OK(info .EQ. -2, "nev = n: info = -2")
  CALL OK(ALL(ans .EQ. 0.0_DFP), "nev = n: ans = 0")
END BLOCK

! Test 6: NCV = nev is not accepted
BLOCK
  REAL(DFP) :: ans(2)
  INTEGER(I4B) :: info

  ans = SymSchurLargestEigenVal(A=matA, B=matB5, nev=2, NCV=2, &
                                info=info)
  CALL OK(info .EQ. -3, "NCV = nev: info = -3")
  CALL OK(ALL(ans .EQ. 0.0_DFP), "NCV = nev: ans = 0")
END BLOCK

CALL DEALLOCATE(matA)
CALL DEALLOCATE(matB5)
CALL DEALLOCATE(matB1)

CONTAINS

! Factor A with SuperLU, so that the Schur products can use the factors
SUBROUTINE Factor(mat)
  TYPE(CSRMatrix_), INTENT(INOUT) :: mat

  REAL(DFP) :: b(SIZE(mat%csr%IA) - 1)
  INTEGER(I4B) :: info

  b = 1.0_DFP
  CALL LinSolve(A=mat, B=b, isFactored=.FALSE._LGT, info=info)
  CALL OK(info .EQ. 0, "LinSolve: A is factored")
END SUBROUTINE Factor

! nrow x ncol CSR matrix with mat(i, i) = d(i), other entries zero
SUBROUTINE InitiateDiag(mat, d, nrow, ncol)
  TYPE(CSRMatrix_), INTENT(INOUT) :: mat
  REAL(DFP), INTENT(IN) :: d(:)
  INTEGER(I4B), INTENT(IN) :: nrow
  INTEGER(I4B), INTENT(IN) :: ncol

  INTEGER(I4B) :: IA(nrow + 1), JA(SIZE(d)), ii

  IA(1) = 1
  DO ii = 1, nrow
    IA(ii + 1) = IA(ii)
    IF (ii .LE. SIZE(d)) IA(ii + 1) = IA(ii) + 1
  END DO
  JA = [(ii, ii=1, SIZE(d))]
  CALL Initiate(obj=mat, A=d, IA=IA, JA=JA, ncol=ncol)
END SUBROUTINE InitiateDiag

END PROGRAM main
