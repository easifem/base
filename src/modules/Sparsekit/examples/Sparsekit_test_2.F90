!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Special branches of the routines
!
! Covers permutations with many cycles, the optional modes of the format
! conversions and filters, the ILU factorizations, errors in input files
! and graphs with several components.
!
! Each result line counts the checks of one group. The program stops at the
! first check that fails.

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Sparsekit, ONLY: COOToCSRInPlace
USE Sparsekit, ONLY: CSRCleanUp
USE Sparsekit, ONLY: CSRFilter
USE Sparsekit, ONLY: CSRReadBinary
USE Sparsekit, ONLY: CSRReadText
USE Sparsekit, ONLY: CSRToCOO
USE Sparsekit, ONLY: CSRToDense
USE Sparsekit, ONLY: CSRToMSR
USE Sparsekit, ONLY: CSRTransposeInPlace
USE Sparsekit, ONLY: DenseToCSR
USE Sparsekit, ONLY: GetLevelSets
USE Sparsekit, ONLY: ILU0
USE Sparsekit, ONLY: ILUD
USE Sparsekit, ONLY: ILUDP
USE Sparsekit, ONLY: ILUGMRES
USE Sparsekit, ONLY: ILUK
USE Sparsekit, ONLY: ILUT
USE Sparsekit, ONLY: ILUTP
USE Sparsekit, ONLY: LUSolve
USE Sparsekit, ONLY: MILU0
USE Sparsekit, ONLY: MSRFilter
USE Sparsekit, ONLY: MSRToCSR
USE Sparsekit, ONLY: PermuteIntVector
USE Sparsekit, ONLY: PermuteRealVector
USE Test_Method, ONLY: OK
IMPLICIT NONE
INTEGER(I4B), PARAMETER :: cap = 128, ld = 8
INTEGER(I4B) :: checks = 0
CALL permutations()
CALL EndGroup('permutations')
CALL conversions()
CALL EndGroup('conversions')
CALL filters()
CALL EndGroup('filters')
CALL factors()
CALL EndGroup('factors')
CALL io_errors()
CALL EndGroup('io errors')
CALL graph_components()
CALL EndGroup('graph components')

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

SUBROUTINE close_enough(actual, expected, label)
  REAL(DFP), INTENT(IN) :: actual(:), expected(:)
  CHARACTER(*), INTENT(IN) :: label
  CALL require(ALL(ABS(actual - expected) .LT. 1.e-8_DFP*(1 + &
    ABS(expected))), label)
END SUBROUTINE close_enough

SUBROUTINE permutations()
  INTEGER(I4B) :: n, shift, i, p(ld), saved(ld), iv(ld), want(ld)
  REAL(DFP) :: v(ld), expected(ld)
  DO n = 1, ld
    DO shift = 0, n - 1
      p(1:n) = [(MOD(i + shift - 1, n) + 1, i=1, n)]; saved = p
      v(1:n) = [(REAL(i*i, DFP), i=1, n)]
      iv(1:n) = [(i*i, i=1, n)]
      expected(p(1:n)) = v(1:n); want(p(1:n)) = iv(1:n)
      CALL PermuteRealVector(n, v, p)
      CALL close_enough(v(1:n), expected(1:n), 'real permutation cycles')
      CALL require(ALL(p(1:n) .EQ. saved(1:n)), 'real permutation restored')
      CALL PermuteIntVector(n, iv, p)
      CALL require(ALL(iv(1:n) .EQ. want(1:n)), 'integer permutation cycles')
      CALL require(ALL(p(1:n) .EQ. saved(1:n)), &
        'integer permutation restored')
    END DO
  END DO
END SUBROUTINE permutations

SUBROUTINE conversions()
  INTEGER(I4B) :: i, j, status, nnz, ncol, ja(cap), ia(cap), jc(cap), &
    ir(cap), &
    jb(cap), work(cap)
  REAL(DFP) :: d(ld, ld), out(ld, ld), a(cap), b(cap), c(cap)
  d = 0
  DO j = 1, 4
    DO i = 1, 3
      IF (MOD(i + j, 3) .NE. 0) d(i, j) = REAL(i - 2*j, DFP)
    END DO
  END DO
  CALL DenseToCSR(3, 4, cap, d, ld, a, ja, ia, status)
  CALL CSRToCOO(3, 3, cap, a, ja, ia, nnz, b, ir, jc, status)
  ! Reverse the input order to exercise several independent chasing cycles.
  c(1:nnz) = b(nnz:1:-1); jb(1:nnz) = jc(nnz:1:-1); work(1:nnz) = ir(nnz:1:-1)
  CALL COOToCSRInPlace(3, nnz, 1, c, jb, work, ir)
  CALL CSRToDense(3, 4, c, jb, work, out, ld, status)
  CALL close_enough(RESHAPE(out(1:3, 1:4), [12]), RESHAPE(d(1:3, 1:4), &
    [12]), 'in-place COO chasing')
  ncol = 4
  CALL CSRTransposeInPlace(3, ncol, a, ja, ia, work, status)
  CALL require(status .EQ. 0 .AND. ncol .EQ. 4, 'in-place transpose status')
  CALL CSRToDense(4, 3, a, ja, ia, out, ld, status)
  CALL close_enough(RESHAPE(out(1:4, 1:3), [12]), RESHAPE(TRANSPOSE(d(1:3, &
    1:4)), [12]), 'transpose chasing')
END SUBROUTINE conversions

SUBROUTINE filters()
  INTEGER(I4B) :: ja(cap), ia(4), jb(cap), ib(4), jmsr(cap), work(cap), i, &
    j, &
    job, status
  REAL(DFP) :: d(3, 3), want(3, 3), out(3, 3), a(cap), b(cap), msr(cap), &
    tmp(cap), norm
  d = RESHAPE([4.0_DFP, -1.0_DFP, 0.3_DFP, &
    0.1_DFP, 5.0_DFP, -0.4_DFP, -0.2_DFP, 0.01_DFP, &
      6.0_DFP], [3, 3])
  CALL DenseToCSR(3, 3, cap, d, 3, a, ja, ia, status)
  CALL CSRToMSR(3, a, ja, ia, msr, jmsr, tmp, work)
  DO job = 0, 3
    want = d
    DO i = 1, 3
      SELECT CASE (job)
      CASE (2)
        norm = SQRT(SUM(d(i, :)**2))
      CASE (3)
        norm = MAXVAL(ABS(d(i, :)))
      CASE default
        norm = 1
      END SELECT
      DO j = 1, 3
        IF (ABS(want(i, j)) .LE. 0.1_DFP*norm) want(i, j) = 0
      END DO
    END DO
    status = 0
    CALL CSRFilter(3, job, 0.1_DFP, a, ja, ia, b, jb, ib, cap, status)
    CALL require(status .EQ. 0, 'CSR filter status')
    CALL CSRToDense(3, 3, b, jb, ib, out, 3, status)
    CALL close_enough(RESHAPE(out, [9]), RESHAPE(want, [9]), &
      'CSR norm selection')
    b = msr; jb = jmsr; status = 0
    CALL MSRFilter(3, job, 0.1_DFP, msr, jmsr, b, jb, cap, status)
    CALL MSRToCSR(3, b, jb, tmp, work, ib, a, ja)
    CALL CSRToDense(3, 3, tmp, work, ib, out, 3, status)
    CALL close_enough(RESHAPE(out, [9]), RESHAPE(want, [9]), &
      'MSR norm selection')
    ! MSR conversion workspace above destroys a/ja; restore the CSR input.
    CALL DenseToCSR(3, 3, cap, d, 3, a, ja, ia, status)
  END DO
  status = 0
  CALL CSRFilter(3, 1, 0.0_DFP, a, ja, ia, b, jb, ib, 1, status)
  CALL require(status .NE. 0, 'filter capacity failure')
  ! Removes duplicates with repeated scans and lower/upper partitioning.
  a(1:7) = [2.0_DFP, 1.0_DFP, 3.0_DFP, 4.0_DFP, 1.0_DFP, &
    5.0_DFP, 0.0_DFP]
  ja(1:7) = [2, 1, 2, 2, 1, 3, 3]; ia = [1, 4, 6, 8]
  d = 0; d(1, 1) = 1; d(1, 2) = 5; d(2, 1) = 1; d(2, 2) = 4; d(3, 3) = 5
  CALL CSRCleanUp(3, 1, 3, a, ja, ia, jb, work)
  CALL CSRToDense(3, 3, a, ja, ia, out, 3, status)
  CALL close_enough(RESHAPE(out, [9]), RESHAPE(d, [9]), &
    'duplicate cleanup and ordering')
END SUBROUTINE filters

SUBROUTINE factors()
  INTEGER(I4B), PARAMETER :: n = 5
  INTEGER(I4B) :: ja(cap), ia(n + 1), jlu(cap), ju(n), work(3*n), &
    levels(cap), &
    iperm(2*n), status, i, which, im
  REAL(DFP) :: d(n, n), a(cap), alu(cap), w(n), rhs(n), sol(n), exact(n), &
    vv(n, 4), eps
  d = 0
  DO i = 1, n
    d(i, i) = 4
    IF (i .LT. n) THEN
      d(i, i + 1) = -1; d(i + 1, i) = -1
    END IF
  END DO
  exact = [(REAL(i, DFP), i=1, n)]; rhs = MATMUL(d, exact)
  DO which = 1, 5
    CALL DenseToCSR(n, n, cap, d, n, a, ja, ia, status)
    SELECT CASE (which)
    CASE (1)
      CALL ILUK(n, a, ja, ia, 0, alu, jlu, ju, levels, cap, w, work, status)
    CASE (2)
      CALL MILU0(n, a, ja, ia, alu, jlu, ju, work, status)
    CASE (3)
      CALL ILUD(n, a, ja, ia, 0.0_DFP, 0.0_DFP, alu, jlu, ju, cap, w, &
        work, status)
    CASE (4)
      CALL ILUTP(n, a, ja, ia, n, 0.0_DFP, 0.0_DFP, n, alu, jlu, ju, &
        cap, w, work, iperm, status)
    CASE (5)
      CALL ILUDP(n, a, ja, ia, 0.0_DFP, 0.0_DFP, 0.0_DFP, n, alu, &
        jlu, ju, cap, w, work, iperm, status)
    END SELECT
    CALL require(status .EQ. 0, 'factorization variants')
    CALL LUSolve(n, rhs, sol, alu, jlu, ju)
    CALL close_enough(sol, exact, 'factorization known solution')
  END DO
  CALL ILUT(n, a, ja, ia, -1, 0.0_DFP, alu, jlu, ju, cap, w, work, status)
  CALL require(status .EQ. -4, 'negative fill rejected')
  ! Identity preconditioning forces restarted GMRES to perform multiple steps.
  d = 0
  DO i = 1, n
    d(i, i) = 1
  END DO
  CALL DenseToCSR(n, n, cap, d, n, a, ja, ia, status)
  CALL ILU0(n, a, ja, ia, alu, jlu, ju, work, status)
  DO i = 1, n
    d(i, i) = 4
    IF (i .LT. n) THEN
      d(i, i + 1) = -1; d(i + 1, i) = -1
    END IF
  END DO
  CALL DenseToCSR(n, n, cap, d, n, a, ja, ia, status)
  sol = 0; rhs = MATMUL(d, exact); eps = 1.e-11_DFP; im = 2
  CALL ILUGMRES(n, im, rhs, sol, vv, eps, 500, 0, a, ja, ia, alu, jlu, ju, &
    status)
  CALL require(status .EQ. 0, 'restarted ILUGMRES convergence')
  CALL close_enough(sol, exact, 'restarted ILUGMRES solution')
  sol = 0; rhs = MATMUL(d, exact); eps = 1.e-14_DFP
  CALL ILUGMRES(n, im, rhs, sol, vv, eps, 1, 0, a, ja, ia, alu, jlu, ju, &
    status)
  CALL require(status .EQ. 1, 'ILUGMRES iteration limit')
  sol = exact; rhs = MATMUL(d, exact)
  CALL ILUGMRES(n, im, rhs, sol, vv, eps, 100, 0, a, ja, ia, alu, jlu, ju, &
    status)
  CALL require(status .EQ. -1, 'ILUGMRES exact initial solution')
END SUBROUTINE factors

SUBROUTINE io_errors()
  INTEGER(I4B) :: scenario, n, nnz, ja(cap), ia(5), status
  REAL(DFP) :: a(cap)
  DO scenario = 1, 4
    OPEN (unit=41, status='scratch', form='formatted')
    SELECT CASE (scenario)
    CASE (1)
      WRITE (41, *) 0
    CASE (2)
      ! Empty file takes the end-of-file path.
    CASE (3)
      WRITE (41, '(a)') 'invalid dimension'
    CASE (4)
      WRITE (41, *) 2
      WRITE (41, *) 1, 2, cap + 2
    END SELECT
    REWIND (41)
    CALL CSRReadText(4, cap, n, nnz, a, ja, ia, 41, status)
    SELECT CASE (scenario)
    CASE (1)
      CALL require(status .EQ. 3 .AND. n .EQ. 0, 'formatted invalid size')
    CASE (2)
      CALL require(status .EQ. 2 .AND. n .EQ. 0, 'formatted EOF')
    CASE (3)
      CALL require(status .EQ. 1 .AND. n .EQ. 0, 'formatted read error')
    CASE (4)
      CALL require(status .EQ. 4 .AND. n .EQ. 0, 'formatted invalid capacity')
    END SELECT
    CLOSE (41)
  END DO
  OPEN (unit=41, status='scratch', form='unformatted')
  CALL CSRReadBinary(4, cap, n, nnz, a, ja, ia, 41, status)
  CALL require(status .EQ. 2 .AND. n .EQ. 0, 'unformatted EOF')
  CLOSE (41)
END SUBROUTINE io_errors

SUBROUTINE graph_components()
  INTEGER(I4B) :: ia(7), ja(6), mask(6), order(6), RESULT(6), levels(7), &
    nlev, i
  ! Three separate undirected edges, traversed in reverse vertex order.
  ia = [1, 2, 3, 4, 5, 6, 7]; ja = [2, 1, 4, 3, 6, 5]
  mask = 1; order = [6, 5, 4, 3, 2, 1]; RESULT = 0; RESULT(1) = 6
  CALL GetLevelSets(6, ja, ia, 1, order, mask, 1, RESULT, levels, nlev)
  CALL require(nlev .EQ. 6, 'disconnected BFS level count')
  DO i = 1, 6
    CALL require(COUNT(RESULT .EQ. i) .EQ. 1, 'disconnected BFS permutation')
  END DO
  CALL require(ALL(mask .EQ. 1), 'BFS masks restored')
END SUBROUTINE graph_components

END PROGRAM main
