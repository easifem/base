!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Conversions, products, solvers, graphs and files
!
! Compares the results with dense matrices. The matrices include zero
! matrices, empty rows, dense matrices and matrices of size one. The test
! also covers ILU factorizations, iterative solvers, graph routines, and
! reading and writing of files.
!
! Each result line counts the checks of one group. The program stops at the
! first check that fails.

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Sparsekit, ONLY: BiCG
USE Sparsekit, ONLY: BiCGPivot
USE Sparsekit, ONLY: BiCGStab
USE Sparsekit, ONLY: CG
USE Sparsekit, ONLY: CGNR
USE Sparsekit, ONLY: COOToCSR
USE Sparsekit, ONLY: CSCDisplayInfo
USE Sparsekit, ONLY: CSCReadHarwellBoeing
USE Sparsekit, ONLY: CSCWriteHarwellBoeing
USE Sparsekit, ONLY: CSRAddScaled
USE Sparsekit, ONLY: CSRGetConnectedComponents
USE Sparsekit, ONLY: CSRGetFrobeniusNorm
USE Sparsekit, ONLY: CSRMatMul
USE Sparsekit, ONLY: CSRMatVec
USE Sparsekit, ONLY: CSRPermuteConnectedComponents
USE Sparsekit, ONLY: CSRReadBinary
USE Sparsekit, ONLY: CSRReadText
USE Sparsekit, ONLY: CSRRectToCSC
USE Sparsekit, ONLY: CSRRectTransposeMatVec
USE Sparsekit, ONLY: CSRToCOO
USE Sparsekit, ONLY: CSRToCSC
USE Sparsekit, ONLY: CSRToDense
USE Sparsekit, ONLY: CSRToELL
USE Sparsekit, ONLY: CSRToJAD
USE Sparsekit, ONLY: CSRToMSR
USE Sparsekit, ONLY: CSRTransposeMatVec
USE Sparsekit, ONLY: CSRWriteBinary
USE Sparsekit, ONLY: CSRWriteText
USE Sparsekit, ONLY: DenseToCSR
USE Sparsekit, ONLY: DQGMRES
USE Sparsekit, ONLY: ELLMatVec
USE Sparsekit, ONLY: ELLToCSR
USE Sparsekit, ONLY: FGMRES
USE Sparsekit, ONLY: FOM
USE Sparsekit, ONLY: GetLevelSets
USE Sparsekit, ONLY: GetMulticolorOrdering
USE Sparsekit, ONLY: GetRandomPermutation
USE Sparsekit, ONLY: GMRES
USE Sparsekit, ONLY: ILU0
USE Sparsekit, ONLY: ILUT
USE Sparsekit, ONLY: JADToCSR
USE Sparsekit, ONLY: LUSolve
USE Sparsekit, ONLY: LUTransposeSolve
USE Sparsekit, ONLY: MSRMatVec
USE Sparsekit, ONLY: MSRToCSR
USE Sparsekit, ONLY: TFQMR
USE Test_Method, ONLY: OK
IMPLICIT NONE
INTEGER(I4B), PARAMETER :: cap = 512, maxn = 12
INTEGER(I4B) :: n, trial, i, j, k, nz, ierr, nd, nnz, unit, nr
INTEGER(I4B) :: ja(cap), ia(maxn + 1), jb(cap), ib(maxn + 1), jc(cap), &
  ic(maxn + 1)
INTEGER(I4B) :: ir(cap), col(cap), work(cap), perm(maxn), offs(maxn), &
  je(maxn, maxn)
REAL(DFP) :: a(cap), b(cap), c(cap), dense(maxn, maxn), back(maxn, maxn)
REAL(DFP) :: x(maxn), y(maxn), expected(maxn), wk(cap), ell(maxn, maxn), &
  norm
INTEGER(I4B) :: checks = 0

! Deterministic cases include zero matrices, empty rows, rectangular patterns,
! missing diagonals, dense matrices, negative values, and singleton matrices.
DO n = 1, maxn
  DO trial = 1, 4
    dense = 0
    DO j = 1, n
      DO i = 1, n
        IF (trial .EQ. 4 .OR. (trial .GT. 1 .AND. MOD(7*i + 3*j + trial, 5) &
          .LT. 2)) dense(i, j) = REAL(2*i - 3*j, DFP)/7
      END DO
    END DO
    CALL DenseToCSR(n, n, cap, dense, maxn, a, ja, ia, ierr)
    CALL require(ierr .EQ. 0, 'dense to CSR')
    nz = ia(n + 1) - 1
    CALL CSRToDense(n, n, a, ja, ia, back, maxn, ierr)
    CALL require(ierr .EQ. 0, 'CSR to dense status')
    CALL near(RESHAPE(back(1:n, 1:n), [n*n]), RESHAPE(dense(1:n, 1:n), &
      [n*n]), 'dense round trip')
    x(1:n) = [(REAL(i, DFP)/3, i=1, n)]
    CALL CSRMatVec(n, x, y, a, ja, ia)
    expected(1:n) = MATMUL(dense(1:n, 1:n), x(1:n))
    CALL near(y(1:n), expected(1:n), 'CSR product')
    CALL CSRTransposeMatVec(n, x, y, a, ja, ia)
    CALL near(y(1:n), MATMUL(TRANSPOSE(dense(1:n, 1:n)), x(1:n)), &
      'transpose product')
    CALL CSRToCSC(n, 1, 1, a, ja, ia, b, jb, ib)
    CALL CSRMatVec(n, x, y, b, jb, ib)
    CALL near(y(1:n), MATMUL(TRANSPOSE(dense(1:n, 1:n)), x(1:n)), &
      'CSC conversion')
    CALL CSRToCOO(n, 3, cap, a, ja, ia, nnz, b, ir, col, ierr)
    CALL require(ierr .EQ. 0 .AND. nnz .EQ. nz, 'CSR to COO')
    CALL COOToCSR(n, nnz, b, ir, col, c, jc, ic)
    CALL CSRMatVec(n, x, y, c, jc, ic)
    CALL near(y(1:n), expected(1:n), 'COO round trip')
    CALL CSRToMSR(n, a, ja, ia, b, jb, wk, work)
    CALL MSRMatVec(n, x, y, b, jb)
    CALL near(y(1:n), expected(1:n), 'MSR product')
    CALL MSRToCSR(n, b, jb, c, jc, ic, wk, work)
    CALL CSRMatVec(n, x, y, c, jc, ic)
    CALL near(y(1:n), expected(1:n), 'MSR round trip')
    IF (nz .GT. 0) THEN
      CALL CSRToELL(n, a, ja, ia, n, ell, je, maxn, nd, ierr)
      CALL require(ierr .EQ. 0, 'ELL conversion')
      CALL ELLMatVec(n, x, y, maxn, nd, ell, je)
      CALL near(y(1:n), expected(1:n), 'ELL product')
      CALL ELLToCSR(n, ell, je, maxn, nd, c, jc, ic, cap, ierr)
      CALL require(ierr .EQ. 0, 'ELL to CSR')
      CALL CSRMatVec(n, x, y, c, jc, ic)
      CALL near(y(1:n), expected(1:n), 'ELL round trip')
      CALL CSRToJAD(n, a, ja, ia, nd, perm, b, jb, work)
      CALL JADToCSR(n, nd, b, jb, work, perm, c, jc, ic)
      CALL CSRMatVec(n, x, y, c, jc, ic)
      CALL near(y(1:n), expected(1:n), 'JAD round trip')
    END IF
    CALL CSRAddScaled(n, n, a, ja, ia, -2.0_DFP, a, ja, ia, c, jc, ic, &
      cap, work, ierr)
    CALL require(ierr .EQ. 0, 'scaled sparse sum')
    CALL CSRMatVec(n, x, y, c, jc, ic)
    CALL near(y(1:n), -expected(1:n), 'scaled sum product')
    CALL CSRMatMul(n, n, 1, a, ja, ia, a, ja, ia, c, jc, ic, cap, work, ierr)
    CALL require(ierr .EQ. 0, 'sparse matrix product')
    CALL CSRMatVec(n, x, y, c, jc, ic)
    CALL near(y(1:n), MATMUL(dense(1:n, 1:n), expected(1:n)), 'sparse square')
    CALL CSRGetFrobeniusNorm(n, .FALSE., a, ja, ia, norm)
    CALL near([norm], [SQRT(SUM(dense(1:n, 1:n)**2))], 'Frobenius norm')
  END DO
END DO
CALL EndGroup('formats, products and sums')

! Symmetric positive definite tridiagonal problem with a known solution.
n = 8; dense = 0
DO i = 1, n
  dense(i, i) = 4
  IF (i .LT. n) THEN
    dense(i, i + 1) = -1; dense(i + 1, i) = -1
  END IF
END DO
CALL DenseToCSR(n, n, cap, dense, maxn, a, ja, ia, ierr)
x(1:n) = [(REAL(i, DFP), i=1, n)]
expected(1:n) = MATMUL(dense(1:n, 1:n), x(1:n))
CALL test_solvers()
CALL EndGroup('solvers')
CALL test_more_solvers()
CALL EndGroup('more solvers')
CALL test_rectangular()
CALL EndGroup('rectangular')
CALL test_graph()
CALL EndGroup('graph')
CALL test_block_components()
CALL EndGroup('block components')
CALL test_io()
CALL EndGroup('io')
! Explicit error paths: insufficient conversion and multiplication storage.
CALL DenseToCSR(n, n, 1, dense, maxn, b, jb, ib, ierr)
CALL require(ierr .NE. 0, 'dense conversion capacity error')
CALL CSRMatMul(n, n, 1, a, ja, ia, a, ja, ia, c, jc, ic, 1, work, ierr)
CALL require(ierr .NE. 0, 'sparse multiplication capacity error')
CALL EndGroup('capacity errors')

CONTAINS

SUBROUTINE require(passed, label)
  LOGICAL(LGT), INTENT(IN) :: passed
  CHARACTER(*), INTENT(IN) :: label
  IF (.NOT. passed) THEN
    CALL OK(.FALSE., label)
    ERROR STOP 1
  END IF
  checks = checks + 1
END SUBROUTINE require

! Writes one result for all checks since the last call
SUBROUTINE EndGroup(label)
  CHARACTER(*), INTENT(IN) :: label
  CHARACTER(20) :: total
  WRITE (total, '(i0)') checks
  CALL OK(checks .GT. 0, label//': '//TRIM(total)//' checks')
  checks = 0
END SUBROUTINE EndGroup

SUBROUTINE near(actual, want, label)
  REAL(DFP), INTENT(IN) :: actual(:), want(:)
  CHARACTER(*), INTENT(IN) :: label
  CALL require(ALL(ABS(actual - want) .LE. 1.e-10_DFP*(1 + ABS(want))), &
    label)
END SUBROUTINE near

SUBROUTINE test_solvers()
  INTEGER(I4B) :: jlu(cap), ju(maxn), jw(3*maxn), ipar(16), step
  REAL(DFP) :: alu(cap), sol(maxn), fpar(16), w(5*maxn), tmp(maxn)
  CALL ILU0(n, a, ja, ia, alu, jlu, ju, work, ierr)
  CALL require(ierr .EQ. 0, 'ILU0 status')
  CALL LUSolve(n, expected, sol, alu, jlu, ju)
  CALL near(sol(1:n), x(1:n), 'ILU0 exact tridiagonal solve')
  CALL LUTransposeSolve(n, expected, sol, alu, jlu, ju)
  CALL near(sol(1:n), x(1:n), 'transposed ILU solve')
  CALL ILUT(n, a, ja, ia, n, 0.0_DFP, alu, jlu, ju, cap, tmp, jw, ierr)
  CALL require(ierr .EQ. 0, 'ILUT status')
  CALL LUSolve(n, expected, sol, alu, jlu, ju)
  CALL near(sol(1:n), x(1:n), 'ILUT solve')
  ipar = 0; fpar = 0; sol = 0; w = 0
  ipar(3) = 1; ipar(4) = SIZE(w); ipar(6) = 100
  fpar(1) = 1.e-12_DFP; fpar(2) = 1.e-14_DFP
  DO step = 1, 200
    CALL CG(n, expected(1:n), sol(1:n), ipar, fpar, w)
    IF (ipar(1) .LE. 0) EXIT
    CALL require(ipar(1) .EQ. 1, 'CG reverse communication request')
    CALL CSRMatVec(n, w(ipar(8):), w(ipar(9):), a, ja, ia)
  END DO
  CALL require(ipar(1) .EQ. 0 .AND. step .LE. 200, 'CG convergence')
  CALL near(sol(1:n), x(1:n), 'CG known solution')
  CALL near(MATMUL(dense(1:n, 1:n), sol(1:n)), expected(1:n), 'CG residual')
END SUBROUTINE test_solvers

SUBROUTINE test_more_solvers()
  INTEGER(I4B) :: ipar(16), which, step, mode
  REAL(DFP) :: sol(maxn), fpar(16), w(4096)
  DO mode = 0, 3
  DO which = 1, 10
    ipar = 0; fpar = 0; sol = 0; w = 0
    ipar(2) = mode; ipar(3) = 1; ipar(4) = SIZE(w); ipar(5) = n; ipar(6) = 200
    fpar(1) = 1.e-12_DFP; fpar(2) = 1.e-14_DFP
    DO step = 1, 1000
      SELECT CASE (which)
      CASE (1)
        CALL CGNR(n, expected(1:n), sol(1:n), ipar, fpar, w)
      CASE (2)
        CALL BiCG(n, expected(1:n), sol(1:n), ipar, fpar, w)
      CASE (3)
        CALL BiCGStab(n, expected(1:n), sol(1:n), ipar, fpar, w)
      CASE (4)
        CALL TFQMR(n, expected(1:n), sol(1:n), ipar, fpar, w)
      CASE (5)
        CALL FOM(n, expected(1:n), sol(1:n), ipar, fpar, w)
      CASE (6)
        CALL GMRES(n, expected(1:n), sol(1:n), ipar, fpar, w)
      CASE (7)
        CALL DQGMRES(n, expected(1:n), sol(1:n), ipar, fpar, w)
      CASE (8)
        CALL FGMRES(n, expected(1:n), sol(1:n), ipar, fpar, w)
      CASE (9)
        CALL BiCGPivot(n, expected(1:n), sol(1:n), ipar, fpar, w)
      CASE (10)
        CALL CG(n, expected(1:n), sol(1:n), ipar, fpar, w)
      END SELECT
      IF (ipar(1) .LE. 0) EXIT
      CALL require(ipar(1) .GE. 1 .AND. ipar(1) .LE. 6, &
        'iterative communication request')
      IF (ipar(1) .EQ. 1) THEN
        CALL CSRMatVec(n, w(ipar(8):), w(ipar(9):), a, ja, ia)
      ELSE IF (ipar(1) .EQ. 2) THEN
        CALL CSRTransposeMatVec(n, w(ipar(8):), w(ipar(9):), a, ja, ia)
      ELSE
        w(ipar(9):ipar(9) + n - 1) = w(ipar(8):ipar(8) + n - 1)
      END IF
    END DO
    IF (ipar(1) .NE. 0) PRINT *, 'solver number/status:', which, ipar(1)
    CALL require(ipar(1) .EQ. 0 .AND. step .LE. 1000, &
      'iterative solver convergence')
    CALL near(sol(1:n), x(1:n), 'iterative known solution')
  END DO
  END DO
END SUBROUTINE test_more_solvers

SUBROUTINE test_rectangular()
  REAL(DFP) :: d(3, 5), aa(15), xx(5), yy(5), tt(15)
  INTEGER(I4B) :: jj(15), ii(4), jt(15), it(6), r, q, status
  DO q = 1, 5
    DO r = 1, 3
      d(r, q) = REAL(r - q, DFP)
    END DO
  END DO
  xx = [1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP, 5.0_DFP]
  CALL DenseToCSR(3, 5, 15, d, 3, aa, jj, ii, status)
  CALL require(status .EQ. 0, 'rectangular CSR')
  CALL CSRMatVec(3, xx, yy, aa, jj, ii)
  CALL near(yy(1:3), MATMUL(d, xx), 'rectangular product')
  CALL CSRRectTransposeMatVec(5, 3, xx, yy, aa, jj, ii)
  CALL near(yy, MATMUL(TRANSPOSE(d), xx(1:3)), &
    'rectangular transpose product')
  CALL CSRRectToCSC(3, 5, 1, 1, aa, jj, ii, tt, jt, it)
  CALL CSRMatVec(5, xx, yy, tt, jt, it)
  CALL near(yy, MATMUL(TRANSPOSE(d), xx(1:3)), 'rectangular CSC')
END SUBROUTINE test_rectangular

SUBROUTINE test_graph()
  INTEGER(I4B) :: colors(maxn), order(maxn), ptr(maxn + 1), nc, mask(maxn), &
    lev(maxn + 1), nl
  INTEGER(I4B) :: components, marks(maxn), ends(maxn + 1), ii, kk
  order(1:n) = [(ii, ii=1, n)]
  CALL GetMulticolorOrdering(n, ja, ia, nc, colors, ptr, order, n, ierr)
  CALL require(ierr .EQ. 0 .AND. nc .EQ. 2, 'tridiagonal coloring')
  DO ii = 1, n
    DO kk = ia(ii), ia(ii + 1) - 1
      IF (ja(kk) .NE. ii) CALL require(colors(ii) .NE. colors(ja(kk)), &
        'adjacent colors differ')
    END DO
  END DO
  mask = 1; order = 0; perm = 0; perm(1) = 1
  CALL GetLevelSets(n, ja, ia, 1, order, mask, 1, perm, lev, nl)
  CALL require(nl .EQ. n, 'path BFS levels')
  CALL require(ALL(perm(1:n) .EQ. [(ii, ii=1, n)]), 'path BFS order')
  components = n
  CALL CSRGetConnectedComponents(n, 0, components, ends, order, ia, ja, &
    marks, 0, ierr)
  CALL require(ierr .EQ. 0 .AND. components .EQ. 1, 'connected components')
  DO ii = 1, n
    CALL require(COUNT(order(1:n) .EQ. ii) .EQ. 1, &
      'component ordering is bijective')
  END DO
  CALL GetRandomPermutation(n, perm, -HUGE(0))
  DO ii = 1, n
    CALL require(COUNT(perm(1:n) .EQ. ii) .EQ. 1, &
      'random permutation is bijective')
  END DO
END SUBROUTINE test_graph

SUBROUTINE test_block_components()
  REAL(DFP) :: d(4, 4), RESULT(4, 4), aa(16)
  INTEGER(I4B) :: jj(16), ii(5), lpw(4), ns(0:8), scratch(512), nb, status, &
    r, q
  d = 0
  DO r = 1, 4
    d(r, r) = 10 + r
  END DO
  d(1, 3) = 2; d(3, 1) = 3; d(2, 4) = 4; d(4, 2) = 5
  CALL DenseToCSR(4, 4, 16, d, 4, aa, jj, ii, status)
  nb = 1; ns = 0; ns(1) = 4; lpw = [1, 2, 3, 4]; scratch = 0
  CALL CSRPermuteConnectedComponents(4, nb, 8, ns, 1, lpw, aa, jj, ii, 0, &
    status, scratch, SIZE(scratch))
  CALL require(status .EQ. 0 .AND. nb .EQ. 2, 'block connected components')
  CALL CSRToDense(4, 4, aa, jj, ii, RESULT, 4, status)
  DO q = 1, 4
    DO r = 1, 4
      CALL near([RESULT(lpw(r), lpw(q))], [d(r, q)], &
        'block permutation values')
    END DO
  END DO
END SUBROUTINE test_block_components

SUBROUTINE test_io()
  CHARACTER(72) :: title
  CHARACTER(8) :: key
  CHARACTER(3) :: typ
  CHARACTER(2) :: gs
  INTEGER(I4B) :: fmt, job, nrhs, ncol
  REAL(DFP) :: rhs(cap)
  ! The routines get a positive unit number. NEWUNIT may return a negative
  ! one.
  OPEN (unit=40, status='scratch', form='unformatted')
  CALL CSRWriteBinary(n, a, ja, ia, 40, ierr)
  CALL require(ierr .EQ. 0, 'unformatted write')
  CALL CSRReadBinary(maxn, cap, nr, nnz, b, jb, ib, 40, ierr)
  CALL require(ierr .EQ. 0 .AND. nr .EQ. n .AND. nnz .EQ. ia(n + 1) - 1, &
    'unformatted read')
  CALL near(b(1:nnz), a(1:nnz), 'unformatted values')
  CALL require(ALL(ib(1:n + 1) .EQ. ia(1:n + 1)) .AND. &
    ALL(jb(1:nnz) .EQ. ja(1:nnz)), 'unformatted structure')
  CLOSE (40)
  OPEN (unit=40, status='scratch', form='formatted')
  title = 'Modern Fortran regression'; key = 'TEST'; typ = 'RUA'
  CALL CSCDisplayInfo(n, 40, a, ja, ia, .TRUE., title, key, typ, b, jb, ib)
  REWIND (40)
  READ (40, '(a)', iostat=ierr) title
  CALL require(ierr .EQ. 0, 'matrix statistics report')
  CLOSE (40)
  OPEN (unit=40, status='scratch', form='formatted')
  title = 'Format round trip'; key = 'TEST'; typ = 'RUA'; gs = '  '; fmt = 14
  CALL CSCWriteHarwellBoeing(n, n, a, ja, ia, expected, gs, title, key, typ, &
    fmt, 2, 40)
  REWIND (40)
  job = 2; nrhs = cap
  CALL CSCReadHarwellBoeing(maxn, cap, job, 40, b, jb, ib, rhs, nrhs, gs, &
    nr, ncol, nnz, title, key, typ, ierr)
  CALL require(ierr .EQ. 0 .AND. nr .EQ. n .AND. ncol .EQ. n, &
    'Harwell Boeing read')
  CALL near(b(1:nnz), a(1:nnz), 'Harwell Boeing values')
  CLOSE (40)
  OPEN (unit=40, status='scratch', form='formatted')
  fmt = 104
  CALL CSRWriteText(n, a, ja, ia, fmt, 40, ierr)
  CALL require(ierr .EQ. 0, 'formatted CSR write')
  REWIND (40)
  CALL CSRReadText(maxn, cap, nr, nnz, b, jb, ib, 40, ierr)
  CALL require(ierr .EQ. 0 .AND. nr .EQ. n, 'formatted CSR read')
  CALL near(b(1:nnz), a(1:nnz), 'formatted CSR values')
  CLOSE (40)
END SUBROUTINE test_io

END PROGRAM main
