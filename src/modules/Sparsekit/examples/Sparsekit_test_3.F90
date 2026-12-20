!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Routines that the other tests do not call
!
! Compares the results with dense matrices. The test covers conversions
! and products in each storage format, triangular solves, permutations,
! scaling, extraction, sparse sums, reports and partitioners.
!
! Each result line counts the checks of one group. The program stops at the
! first check that fails.

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Sparsekit, ONLY: BNDToCSR
USE Sparsekit, ONLY: BSRToCSR
USE Sparsekit, ONLY: COOToCSRInPlace
USE Sparsekit, ONLY: COOToELL
USE Sparsekit, ONLY: CSCDisplayInfo
USE Sparsekit, ONLY: CSCGetAverageColumnLength
USE Sparsekit, ONLY: CSCGetDiagonalDominance
USE Sparsekit, ONLY: CSCGetRowColumnLengths
USE Sparsekit, ONLY: CSCGetSkylineSize
USE Sparsekit, ONLY: CSCReadHarwellBoeing
USE Sparsekit, ONLY: CSCUnitLowerSolve
USE Sparsekit, ONLY: CSCUnitUpperSolve
USE Sparsekit, ONLY: CSCWriteHarwellBoeing
USE Sparsekit, ONLY: CSRAdd
USE Sparsekit, ONLY: CSRAddBlock
USE Sparsekit, ONLY: CSRAddCount
USE Sparsekit, ONLY: CSRAddDiagonal
USE Sparsekit, ONLY: CSRAddScaledSorted
USE Sparsekit, ONLY: CSRAddScaledTranspose
USE Sparsekit, ONLY: CSRAddSorted
USE Sparsekit, ONLY: CSRAddTranspose
USE Sparsekit, ONLY: CSRApplyMask
USE Sparsekit, ONLY: CSRCleanUp
USE Sparsekit, ONLY: CSRCopy
USE Sparsekit, ONLY: CSRDisplay
USE Sparsekit, ONLY: CSRDivideRows
USE Sparsekit, ONLY: CSRFilter
USE Sparsekit, ONLY: CSRGetBandPart
USE Sparsekit, ONLY: CSRGetBandwidth
USE Sparsekit, ONLY: CSRGetBlockColumns
USE Sparsekit, ONLY: CSRGetColumnNorms
USE Sparsekit, ONLY: CSRGetConnectedComponents
USE Sparsekit, ONLY: CSRGetDiagonal
USE Sparsekit, ONLY: CSRGetDiagonalDistance
USE Sparsekit, ONLY: CSRGetDiagonalPositions
USE Sparsekit, ONLY: CSRGetElement
USE Sparsekit, ONLY: CSRGetLower
USE Sparsekit, ONLY: CSRGetLowerLevels
USE Sparsekit, ONLY: CSRGetLowerUpperBandwidth
USE Sparsekit, ONLY: CSRGetRowMaxAbs
USE Sparsekit, ONLY: CSRGetRowNorms
USE Sparsekit, ONLY: CSRGetSubmatrix
USE Sparsekit, ONLY: CSRGetSymmetry
USE Sparsekit, ONLY: CSRGetUpper
USE Sparsekit, ONLY: CSRGetUpperStart
USE Sparsekit, ONLY: CSRMatMul
USE Sparsekit, ONLY: CSRMatMulCount
USE Sparsekit, ONLY: CSRNormalizeColumns
USE Sparsekit, ONLY: CSRNormalizeRows
USE Sparsekit, ONLY: CSRPermute
USE Sparsekit, ONLY: CSRPermuteColumns
USE Sparsekit, ONLY: CSRPermuteConnectedComponents
USE Sparsekit, ONLY: CSRPermuteRows
USE Sparsekit, ONLY: CSRReadSMMS
USE Sparsekit, ONLY: CSRReadText
USE Sparsekit, ONLY: CSRRectToCSC
USE Sparsekit, ONLY: CSRScaleColumns
USE Sparsekit, ONLY: CSRScaleRows
USE Sparsekit, ONLY: CSRShiftDiagonal
USE Sparsekit, ONLY: CSRSort
USE Sparsekit, ONLY: CSRToBND
USE Sparsekit, ONLY: CSRToBSR
USE Sparsekit, ONLY: CSRToCOO
USE Sparsekit, ONLY: CSRToCSC
USE Sparsekit, ONLY: CSRToDense
USE Sparsekit, ONLY: CSRToDIA
USE Sparsekit, ONLY: CSRToJAD
USE Sparsekit, ONLY: CSRToLNK
USE Sparsekit, ONLY: CSRToMSR
USE Sparsekit, ONLY: CSRToSSK
USE Sparsekit, ONLY: CSRToSSR
USE Sparsekit, ONLY: CSRToSSS
USE Sparsekit, ONLY: CSRToUSS
USE Sparsekit, ONLY: CSRToVBR
USE Sparsekit, ONLY: CSRTransposeInPlace
USE Sparsekit, ONLY: CSRUnitLowerSolve
USE Sparsekit, ONLY: CSRUnitUpperSolve
USE Sparsekit, ONLY: CSRWriteText
USE Sparsekit, ONLY: DenseToCSR
USE Sparsekit, ONLY: DIAMatVec
USE Sparsekit, ONLY: DIAToCSR
USE Sparsekit, ONLY: ELLMatVec
USE Sparsekit, ONLY: GetImportantDiagonals
USE Sparsekit, ONLY: GetIndependentSet
USE Sparsekit, ONLY: GetIndependentSetByDegree
USE Sparsekit, ONLY: GetIndependentSetMinDegree
USE Sparsekit, ONLY: GetIndependentSetRandom
USE Sparsekit, ONLY: GetIndependentSetVertexCover
USE Sparsekit, ONLY: GetPeripheralNode
USE Sparsekit, ONLY: ILU0
USE Sparsekit, ONLY: ILUGMRES
USE Sparsekit, ONLY: ILUK
USE Sparsekit, ONLY: ILUT
USE Sparsekit, ONLY: ILUTP
USE Sparsekit, ONLY: JADMatVec
USE Sparsekit, ONLY: JADToCSR
USE Sparsekit, ONLY: LNKToCSR
USE Sparsekit, ONLY: MILU0
USE Sparsekit, ONLY: MSCLowerSolve
USE Sparsekit, ONLY: MSCUpperSolve
USE Sparsekit, ONLY: MSRCopy
USE Sparsekit, ONLY: MSRFilter
USE Sparsekit, ONLY: MSRLevelLowerSolve
USE Sparsekit, ONLY: MSRLowerSolve
USE Sparsekit, ONLY: MSRToCSR
USE Sparsekit, ONLY: MSRUpperSolve
USE Sparsekit, ONLY: PartitionByCenters
USE Sparsekit, ONLY: PartitionByCentersTwoWay
USE Sparsekit, ONLY: PartitionByDissection
USE Sparsekit, ONLY: PartitionByLevelSets
USE Sparsekit, ONLY: PermuteIntVector
USE Sparsekit, ONLY: PermuteRealVector
USE Sparsekit, ONLY: PlotPic
USE Sparsekit, ONLY: PlotPostScript
USE Sparsekit, ONLY: SSKToSSR
USE Sparsekit, ONLY: SSRToCSR
USE Sparsekit, ONLY: SSRToCSRBasic
USE Sparsekit, ONLY: SSSToCSR
USE Sparsekit, ONLY: USSToCSR
USE Sparsekit, ONLY: VBRDisplayInfo
USE Sparsekit, ONLY: VBRMatVec
USE Sparsekit, ONLY: VBRToCSR
USE Sparsekit, ONLY: WriteSMMS
USE Test_Method, ONLY: OK
IMPLICIT NONE
INTEGER(I4B), PARAMETER :: n = 6, cap = 400, ld = n
REAL(DFP), PARAMETER :: tol = 1.0e-12_DFP
REAL(DFP) :: dmat(ld, n), smat(ld, n), x(n), y(n), want(n)
REAL(DFP) :: a(cap), s(cap)
INTEGER(I4B) :: ja(cap), ia(n + 1), js(cap), is(n + 1)
INTEGER(I4B) :: checks = 0

CALL setup()
CALL test_dia()
CALL EndGroup('dia')
CALL test_bsr()
CALL EndGroup('bsr')
CALL test_band()
CALL EndGroup('band')
CALL test_skyline()
CALL EndGroup('skyline')
CALL test_symmetric_formats()
CALL EndGroup('symmetric formats')
CALL test_vbr()
CALL EndGroup('vbr')
CALL test_linked_and_coo()
CALL EndGroup('linked and coo')
CALL test_jagged()
CALL EndGroup('jagged')
CALL test_format_edge_cases()
CALL EndGroup('format edge cases')
CALL test_vbr_edge_cases()
CALL EndGroup('vbr edge cases')
CALL test_rectangular_vbr()
CALL EndGroup('rectangular vbr')
CALL test_triangular()
CALL EndGroup('triangular')
CALL test_level_scheduling()
CALL EndGroup('level scheduling')
CALL test_unary()
CALL EndGroup('unary')
CALL test_unary_edge_cases()
CALL EndGroup('unary edge cases')
CALL test_addblk_edge_cases()
CALL EndGroup('addblk edge cases')
CALL test_ilut_edge_cases()
CALL EndGroup('ilut edge cases')
CALL test_pgmres_edge_cases()
CALL EndGroup('pgmres edge cases')
CALL test_permutations()
CALL EndGroup('permutations')
CALL test_scaling()
CALL EndGroup('scaling')
CALL test_sums()
CALL EndGroup('sums')
CALL test_transpose_sums()
CALL EndGroup('transpose sums')
CALL test_sum_edge_cases()
CALL EndGroup('sum edge cases')
CALL test_info()
CALL EndGroup('info')
CALL test_info_edge_cases()
CALL EndGroup('info edge cases')
CALL test_io_edge_cases()
CALL EndGroup('io edge cases')
CALL test_independent_sets()
CALL EndGroup('independent sets')
CALL test_components()
CALL EndGroup('components')
CALL test_report()
CALL EndGroup('report')
CALL test_partitioners()
CALL EndGroup('partitioners')
CALL test_postscript()
CALL EndGroup('postscript')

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

SUBROUTINE near(actual, expected, label)
  REAL(DFP), INTENT(IN) :: actual(:), expected(:)
  CHARACTER(*), INTENT(IN) :: label
  CALL require(SIZE(actual) .EQ. SIZE(expected), label//' (size)')
  CALL require(ALL(ABS(actual - expected) .LE. tol*(1 + ABS(expected))), &
    label)
END SUBROUTINE near

! Compare a CSR matrix with a dense reference.
SUBROUTINE same(nrow, ncol, b, jb, ib, ref, label)
  INTEGER(I4B), INTENT(IN) :: nrow, ncol, jb(*), ib(*)
  REAL(DFP), INTENT(IN) :: b(*), ref(:, :)
  CHARACTER(*), INTENT(IN) :: label
  REAL(DFP) :: work(ld, ld)
  INTEGER(I4B) :: ierr
  CALL CSRToDense(nrow, ncol, b, jb, ib, work, ld, ierr)
  CALL require(ierr .EQ. 0, label//' (CSRToDense)')
  CALL near(RESHAPE(work(1:nrow, 1:ncol), [nrow*ncol]), &
            RESHAPE(ref(1:nrow, 1:ncol), [nrow*ncol]), label)
END SUBROUTINE same

SUBROUTINE to_csr(ref, b, jb, ib)
  REAL(DFP), INTENT(IN) :: ref(ld, n)
  REAL(DFP), INTENT(OUT) :: b(cap)
  INTEGER(I4B), INTENT(OUT) :: jb(cap), ib(n + 1)
  INTEGER(I4B) :: ierr
  CALL DenseToCSR(n, n, cap, ref, ld, b, jb, ib, ierr)
  CALL require(ierr .EQ. 0, 'DenseToCSR')
END SUBROUTINE to_csr

SUBROUTINE setup()
  INTEGER(I4B) :: i, j
  ! Nonsymmetric values on a symmetric pattern with a full diagonal.
  dmat = 0
  smat = 0
  DO j = 1, n
    DO i = 1, n
      IF (i .EQ. j) THEN
        dmat(i, j) = 10 + i
        smat(i, j) = 10 + i
      ELSE IF (MOD(i + j, 3) .EQ. 0 .OR. ABS(i - j) .EQ. 1) THEN
        dmat(i, j) = (REAL(i - 2*j, DFP) + 0.5_DFP)/4
        smat(i, j) = REAL(i + j, DFP)/5
      END IF
    END DO
  END DO
  CALL to_csr(dmat, a, ja, ia)
  CALL to_csr(smat, s, js, is)
  x = [(REAL(i, DFP)/3, i=1, n)]
  want = MATMUL(dmat(1:n, 1:n), x)
END SUBROUTINE setup

SUBROUTINE test_dia()
  REAL(DFP) :: diag(n, 2*n - 1), ao(cap), b(cap)
  INTEGER(I4B) :: ioff(2*n - 1), ind(2*n - 1), jao(cap), iao(n + 1), &
    jb(cap), &
    ib(n + 1)
  INTEGER(I4B) :: idiag
  idiag = 2*n - 1
  CALL CSRToDIA(n, idiag, 10, a, ja, ia, n, diag, ioff, ao, jao, iao, ind)
  CALL DIAMatVec(n, x, y, diag, n, idiag, ioff)
  CALL near(y, want, 'DIA product')
  CALL DIAToCSR(n, 0, idiag, diag, n, ioff, b, jb, ib)
  CALL same(n, n, b, jb, ib, dmat, 'DIA round trip')
END SUBROUTINE test_dia

SUBROUTINE test_bsr()
  REAL(DFP) :: ao(9, cap), b(cap)
  INTEGER(I4B) :: jao(cap), iao(n + 1), iw(cap), jb(cap), ib(n + 1), m, ierr
  DO m = 2, 3
    CALL CSRToBSR(1, n, m, m*m, a, ja, ia, ao, jao, iao, iw, ierr)
    CALL require(ierr .EQ. 0, 'CSR to BSR')
    CALL BSRToCSR(1, n/m, m, m*m, ao, jao, iao, b, jb, ib)
    CALL same(n, n, b, jb, ib, dmat, 'BSR round trip')
  END DO
END SUBROUTINE test_bsr

SUBROUTINE test_band()
  REAL(DFP) :: abd(2*n, n), b(cap)
  INTEGER(I4B) :: jb(cap), ib(n + 1), lowd, ml, mu, ierr
  lowd = 0
  CALL CSRToBND(n, a, ja, ia, 1, abd, 2*n, lowd, ml, mu, ierr)
  CALL require(ierr .EQ. 0, 'CSR to banded')
  CALL CSRGetLowerUpperBandwidth(n, ja, ia, ml, mu)
  CALL BNDToCSR(n, abd, 2*n, lowd, ml, mu, b, jb, ib, cap, ierr)
  CALL require(ierr .EQ. 0, 'banded to CSR')
  CALL same(n, n, b, jb, ib, dmat, 'banded round trip')
END SUBROUTINE test_band

SUBROUTINE test_skyline()
  REAL(DFP) :: lo(cap), asky(cap), b(cap), ref(ld, n)
  INTEGER(I4B) :: jlo(cap), ilo(n + 1), isky(n + 1), jb(cap), ib(n + 1), &
    ierr, &
    imod, i, j
  CALL CSRGetLower(n, s, js, is, lo, jlo, ilo)
  ref = 0
  DO j = 1, n
    DO i = j, n
      ref(i, j) = smat(i, j)
    END DO
  END DO
  CALL same(n, n, lo, jlo, ilo, ref, 'CSRGetLower')
  DO imod = 0, 2
    CALL CSRToSSK(n, imod, lo, jlo, ilo, asky, isky, cap, ierr)
    CALL require(ierr .EQ. 0, 'CSR to skyline')
    CALL SSKToSSR(n, imod, asky, isky, b, jb, ib, cap, ierr)
    CALL require(ierr .EQ. 0, 'skyline to CSR')
    CALL same(n, n, b, jb, ib, ref, 'skyline round trip')
  END DO
END SUBROUTINE test_skyline

SUBROUTINE test_symmetric_formats()
  REAL(DFP) :: lo(cap), b(cap), diag(n), al(cap), au(cap)
  INTEGER(I4B) :: jlo(cap), ilo(n + 1), jb(cap), ib(n + 1), indu(n), &
    iwk(n + 1), &
    jal(cap), ial(n + 1)
  INTEGER(I4B) :: jau(cap), iau(n + 1), ierr
  ! Symmetric sparse row: lower half only, expanded back to the whole matrix.
  CALL CSRToSSR(n, s, js, is, cap, lo, jlo, ilo, ierr)
  CALL require(ierr .EQ. 0, 'CSR to SSR')
  CALL SSRToCSR(3, 1, n, lo, jlo, ilo, cap, b, jb, ib, indu, iwk, ierr)
  CALL require(ierr .EQ. 0, 'SSR to CSR')
  CALL same(n, n, b, jb, ib, smat, 'SSR round trip')
  ! Unsymmetric sparse skyline.
  CALL CSRToUSS(n, a, ja, ia, diag, al, jal, ial, au, jau, iau)
  CALL USSToCSR(n, b, jb, ib, diag, al, jal, ial, au, jau, iau)
  CALL same(n, n, b, jb, ib, dmat, 'USS round trip')
  ! Symmetric-pattern sparse skyline.
  CALL CSRToSSS(n, a, ja, ia, .TRUE., diag, al, jal, ial, au)
  CALL SSSToCSR(n, b, jb, ib, diag, al, jal, ial, au)
  CALL same(n, n, b, jb, ib, dmat, 'SSS round trip')
END SUBROUTINE test_symmetric_formats

SUBROUTINE test_vbr()
  REAL(DFP) :: bv(cap), b(cap)
  INTEGER(I4B) :: kvstr(n + 1), kvstc(n + 1), ibv(n + 1), jbv(cap), &
    kbv(cap), &
    iwk(cap)
  INTEGER(I4B) :: jb(cap), ib(n + 1), nr, nc, ierr
  CALL CSRToVBR(n, ia, ja, a, nr, nc, kvstr, kvstc, ibv, jbv, kbv, bv, 2, &
    iwk, cap, cap, ierr)
  CALL require(ierr .EQ. 0, 'CSR to VBR')
  CALL VBRMatVec(nr, nc, ibv, jbv, bv, kvstr, kvstc, x, y)
  CALL near(y, want, 'VBR product')
  CALL VBRToCSR(ib, jb, b, nr, kvstr, kvstc, ibv, jbv, kbv, bv, cap, ierr)
  CALL require(ierr .EQ. 0, 'VBR to CSR')
  CALL same(n, n, b, jb, ib, dmat, 'VBR round trip')
END SUBROUTINE test_vbr

SUBROUTINE test_linked_and_coo()
  REAL(DFP) :: b(cap), ao(ld, n), coo(cap)
  INTEGER(I4B) :: link(cap), jb(cap), ib(n + 1), jao(ld, n), ir(cap), &
    jc(cap), &
    nnz, nc, ierr
  CALL CSRToLNK(n, ia, link)
  CALL LNKToCSR(n, a, ja, ia, link, b, jb, ib)
  CALL same(n, n, b, jb, ib, dmat, 'linked list round trip')
  CALL CSRToCOO(n, 3, cap, a, ja, ia, nnz, coo, ir, jc, ierr)
  CALL require(ierr .EQ. 0, 'CSR to COO')
  CALL COOToELL(1, n, nnz, coo, jc, ir, ao, jao, ld, n, nc, ierr)
  CALL require(ierr .EQ. 0, 'COO to ELL')
  CALL ELLMatVec(n, x, y, ld, nc, ao, jao)
  CALL near(y, want, 'COO to ELL product')
  CALL CSRRectToCSC(n, n, 1, 1, a, ja, ia, b, jb, ib)
  CALL same(n, n, b, jb, ib, TRANSPOSE(dmat(1:n, 1:n)), &
    'CSRRectToCSC transpose')
END SUBROUTINE test_linked_and_coo

SUBROUTINE test_jagged()
  REAL(DFP) :: b(cap), z(n)
  INTEGER(I4B) :: jb(cap), iperm(n), work(cap), jdiag, k
  CALL CSRToJAD(n, a, ja, ia, jdiag, iperm, b, jb, work)
  CALL JADMatVec(n, x, y, jdiag, b, jb, work)
  DO k = 1, n
    z(iperm(k)) = y(k)
  END DO
  CALL near(z, want, 'JAD product')
END SUBROUTINE test_jagged

! Rows with one element, missing diagonal elements, empty rows, no nonzeros,
! wide matrices, and output arrays that are one element too small.
SUBROUTINE test_format_edge_cases()
  INTEGER(I4B), PARAMETER :: untouched = -99
  REAL(DFP) :: ref(ld, n), lower(ld, n), b(cap), c(cap), v(4)
  REAL(DFP) :: diag(3), al(cap), au(cap)
  INTEGER(I4B) :: jb(cap), ib(n + 1), jc(cap), ic(n + 1), link(cap), jv(4), &
    iv(4)
  INTEGER(I4B) :: jal(cap), ial(4), jau(cap), iau(4), indu(4), iwk(4)
  INTEGER(I4B) :: iperm(2), ptr(n + 1), jdiag, i, imod, job, ierr

  ! Rows 1 and 2 have one element, row 3 is empty.
  ref = 0
  ref(1, 2) = 3
  ref(2, 1) = 4
  ref(4:6, 1:3) = 5
  CALL to_csr(ref, b, jb, ib)
  ptr = ib
  CALL CSRToLNK(n, ptr, link)
  CALL require(ptr(3) .EQ. 0, 'CSRToLNK empty row')
  CALL LNKToCSR(n, b, jb, ptr, link, c, jc, ic)
  CALL same(n, n, c, jc, ic, ref, 'CSRToLNK single elements')

  ! The diagonal element of row 2 is missing.
  ref = 0
  ref(1, 1) = 1
  ref(1, 2) = 2
  ref(2, 1) = 3
  ref(2, 3) = 4
  ref(3, 2) = 5
  ref(3, 3) = 6
  CALL to_csr(ref, b, jb, ib)
  diag = untouched
  jc = untouched
  CALL CSRToSSS(3, b, jb, ib, .TRUE., diag, al, jal, ial, au)
  CALL near(diag, [1.0_DFP, 0.0_DFP, 6.0_DFP], 'CSRToSSS diagonal')
  CALL SSSToCSR(3, c, jc, ic, diag, al, jal, ial, au)
  CALL require(ic(4) .EQ. 8, 'SSSToCSR count')
  CALL require(ALL(jc(1:7) .EQ. [1, 2, 1, 2, 3, 2, 3]), 'SSSToCSR columns')
  CALL same(3, 3, c, jc, ic, ref, 'SSSToCSR values')
  diag = untouched
  CALL CSRToUSS(3, b, jb, ib, diag, al, jal, ial, au, jau, iau)
  CALL near(diag, [1.0_DFP, 0.0_DFP, 6.0_DFP], 'CSRToUSS diagonal')

  ! Expand lower triangles: row 2 has no diagonal element, and in row 3 it
  ! is the first element.
  v = [1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP]
  jv = [1, 1, 3, 2]
  iv = [1, 2, 3, 5]
  ref = 0
  ref(1, 1) = 1
  ref(1, 2) = 2
  ref(2, 1) = 2
  ref(2, 3) = 4
  ref(3, 2) = 4
  ref(3, 3) = 3
  jc = 1
  CALL SSRToCSRBasic(3, v, jv, iv, cap, c, jc, ic, indu, ierr)
  CALL require(ierr .EQ. 0 .AND. ic(4) .EQ. 7, 'SSRToCSRBasic count')
  CALL same(3, 3, c, jc, ic, ref, 'SSRToCSRBasic diagonal position')

  ! Row 1 is empty, and later row 2.
  DO job = 2, 3
    CALL SSRToCSR(job, 1, 3, v, [2, 3, 2], [1, 1, 2, 4], cap, c, jc, ic, &
      indu, iwk, ierr)
    CALL require(ic(2) .EQ. 1 .AND. ALL(indu(1:3) .EQ. [1, 1, 4]), &
      'SSRToCSR empty first row')
    CALL SSRToCSR(job, 1, 3, v, [3, 1], [1, 2, 2, 3], cap, c, jc, ic, indu, &
      iwk, ierr)
    CALL require(ALL(indu(1:3) .EQ. [1, 2, 3]), 'SSRToCSR empty middle row')
  END DO

  ! Skyline to CSR in place, and with exact and too small arrays.
  lower = 0
  DO i = 1, 3
    lower(i, i) = i
    IF (i .GT. 1) lower(i, i - 1) = 10*i
  END DO
  CALL to_csr(lower, b, jb, ib)
  DO imod = 0, 2
    CALL CSRToSSK(3, imod, b, jb, ib, c, ic, cap, ierr)
    jc = untouched
    CALL SSKToSSR(3, imod, c, ic, al, jc, ial, 4, ierr)
    CALL require(ierr .EQ. 3 .AND. jc(5) .EQ. untouched, &
      'SSKToSSR too small')
    CALL SSKToSSR(3, imod, c, ic, al, jc, ial, 5, ierr)
    CALL require(ierr .EQ. 0, 'SSKToSSR exact size')
    CALL SSKToSSR(3, imod, c, ic, c, jc, ic, cap, ierr)
    CALL same(3, 3, c, jc, ic, lower, 'SSKToSSR in place')
  END DO

  ! No nonzeros.
  iv = untouched
  jv = untouched
  CALL COOToCSRInPlace(3, 0, 1, v, jv, iv, iwk)
  CALL require(ALL(iv .EQ. 1), 'COOToCSRInPlace without nonzeros')
  CALL require(ALL(jv .EQ. untouched), 'COOToCSRInPlace leaves ja')

  ! Two rows, with 5 and 6 elements.
  ref = 0
  ref(1, 1:5) = 2
  ref(2, 1:6) = 3
  CALL to_csr(ref, b, jb, ib)
  CALL CSRToJAD(2, b, jb, ib, jdiag, iperm, c, jc, ptr)
  CALL require(jdiag .EQ. 6 .AND. ALL(iperm .EQ. [2, 1]), 'CSRToJAD wide')
  CALL require(ALL(ptr .EQ. [1, 3, 5, 7, 9, 11, 12]), &
    'CSRToJAD wide pointers')
  CALL JADToCSR(2, jdiag, c, jc, ptr, iperm, b, jb, ib)
  CALL same(2, n, b, jb, ib, ref, 'JAD wide round trip')
END SUBROUTINE test_format_edge_cases

! The last row of the matrix is the longest, and the first row is empty.
! The work array holds old values.
SUBROUTINE test_vbr_edge_cases()
  INTEGER(I4B), PARAMETER :: untouched = -99
  REAL(DFP) :: ref(ld, n), b(cap), bv(cap), c(cap)
  INTEGER(I4B) :: jb(cap), ib(n + 1), jc(cap), ic(n + 1), iwk(cap)
  INTEGER(I4B) :: kvstr(n + 1), kvstc(n + 1), ibv(n + 1), jbv(cap), kbv(cap)
  INTEGER(I4B) :: nr, nc, ierr, first
  DO first = 1, 2
    ref = 0
    IF (first .EQ. 1) ref(1, 1) = 1
    ref(2, 1:4) = 2
    CALL to_csr(ref, b, jb, ib)
    iwk = 1
    CALL CSRToVBR(2, ib, jb, b, nr, nc, kvstr, kvstc, ibv, jbv, kbv, bv, 1, &
      iwk, cap, cap, ierr)
    CALL require(ierr .EQ. 0 .AND. nc .EQ. 3 - first, 'CSRToVBR blocks')
    CALL VBRToCSR(ic, jc, c, nr, kvstr, kvstc, ibv, jbv, kbv, bv, cap, ierr)
    CALL same(2, 4, c, jc, ic, ref, 'CSRToVBR round trip')
  END DO
  ! One 3 x 3 block. Two rows fit, the third does not.
  bv(1:9) = 1
  jc = untouched
  CALL VBRToCSR(ic, jc, c, 1, [1, 4], [1, 4], [1, 2], [1], [1, 10], bv, 9, &
    ierr)
  CALL require(ierr .EQ. 0 .AND. ic(4) .EQ. 10, 'VBRToCSR exact size')
  jc = untouched
  CALL VBRToCSR(ic, jc, c, 1, [1, 4], [1, 4], [1, 2], [1], [1, 10], bv, 8, &
    ierr)
  CALL require(ierr .EQ. -3, 'VBRToCSR too small')
  CALL require(ALL(jc(9:) .EQ. untouched), 'VBRToCSR stays inside ja')
END SUBROUTINE test_vbr_edge_cases

! VBRMatVec on a 5 x 3 matrix and its 3 x 5 transpose, with 1 x 1 blocks.
! The last rows are empty: their result must be zero, and entries of the
! result past the last row must not change.
SUBROUTINE test_rectangular_vbr()
  REAL(DFP), PARAMETER :: untouched = -99
  REAL(DFP) :: v(4), u(5), b(7)
  INTEGER(I4B) :: i
  v = [1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP]
  u = [1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP, 5.0_DFP]
  b = untouched
  CALL VBRMatVec(5, 3, [1, 3, 4, 5, 5, 5], [1, 3, 2, 1], v, [(i, i=1, 6)], &
    [(i, i=1, 4)], u, b)
  CALL near(b(1:5), [7.0_DFP, 6.0_DFP, 4.0_DFP, 0.0_DFP, &
    0.0_DFP], 'VBR product, more rows than columns')
  CALL near(b(6:7), [untouched, untouched], 'VBR tall result length')
  b = untouched
  CALL VBRMatVec(3, 5, [1, 3, 5, 5], [1, 5, 2, 4], v, [(i, i=1, 4)], &
    [(i, i=1, 6)], u, b)
  CALL near(b(1:3), [11.0_DFP, 22.0_DFP, 0.0_DFP], &
    'VBR product, more columns than rows')
  CALL near(b(4:7), [untouched, untouched, untouched, untouched], &
    'VBR wide result length')
END SUBROUTINE test_rectangular_vbr

! MSRLevelLowerSolve with the levels found by CSRGetLowerLevels.
SUBROUTINE test_level_scheduling()
  REAL(DFP) :: lo(ld, n), b(cap), m(cap), work(n), rhs(n), sol(n)
  INTEGER(I4B) :: jb(cap), ib(n + 1), jm(cap), iwk(n + 1)
  INTEGER(I4B) :: lev(n), ilev(n + 1), levnum(n), nlev, i
  ! Row i depends on row i - 2 only, so each level has two rows.
  lo = 0
  DO i = 1, n
    lo(i, i) = i + 1
    IF (i .GT. 2) lo(i, i - 2) = -i
  END DO
  CALL to_csr(lo, b, jb, ib)
  CALL CSRGetLowerLevels(n, jb, ib, nlev, lev, ilev, levnum)
  CALL require(nlev .EQ. n/2, 'level count')
  CALL CSRToMSR(n, b, jb, ib, m, jm, work, iwk)
  m(1:n) = 1/m(1:n)
  rhs = MATMUL(lo(1:n, 1:n), x)
  CALL MSRLevelLowerSolve(n, sol, rhs, m, jm, nlev, lev, ilev)
  CALL near(sol, x, 'MSRLevelLowerSolve')
END SUBROUTINE test_level_scheduling

SUBROUTINE test_triangular()
  REAL(DFP) :: lo(ld, n), up(ld, n), b(cap), bt(cap), m(cap), rhs(n), &
    sol(n)
  INTEGER(I4B) :: jb(cap), ib(n + 1), jbt(cap), ibt(n + 1), jm(cap), &
    iwk(cap), i, j
  lo = 0
  up = 0
  DO j = 1, n
    DO i = 1, n
      IF (i .GT. j) lo(i, j) = dmat(i, j)
      IF (i .LT. j) up(i, j) = dmat(i, j)
    END DO
  END DO
  ! Unit triangular, CSR and CSC: only strict parts are stored.
  CALL to_csr(lo, b, jb, ib)
  rhs = x + MATMUL(lo(1:n, 1:n), x)
  CALL CSRUnitLowerSolve(n, sol, rhs, b, jb, ib)
  CALL near(sol, x, 'CSRUnitLowerSolve')
  CALL CSRToCSC(n, 1, 1, b, jb, ib, bt, jbt, ibt)
  CALL CSCUnitLowerSolve(n, sol, rhs, bt, jbt, ibt)
  CALL near(sol, x, 'CSCUnitLowerSolve')
  CALL to_csr(up, b, jb, ib)
  rhs = x + MATMUL(up(1:n, 1:n), x)
  CALL CSRUnitUpperSolve(n, sol, rhs, b, jb, ib)
  CALL near(sol, x, 'CSRUnitUpperSolve')
  CALL CSRToCSC(n, 1, 1, b, jb, ib, bt, jbt, ibt)
  CALL CSCUnitUpperSolve(n, sol, rhs, bt, jbt, ibt)
  CALL near(sol, x, 'CSCUnitUpperSolve')
  ! Non-unit triangular in MSR/MSC with inverted diagonal.
  DO i = 1, n
    lo(i, i) = dmat(i, i)
    up(i, i) = dmat(i, i)
  END DO
  CALL to_csr(lo, b, jb, ib)
  rhs = MATMUL(lo(1:n, 1:n), x)
  CALL CSRToMSR(n, b, jb, ib, m, jm, bt, iwk)
  m(1:n) = 1/m(1:n)
  CALL MSRLowerSolve(n, sol, rhs, m, jm)
  CALL near(sol, x, 'MSRLowerSolve')
  CALL CSRToCSC(n, 1, 1, b, jb, ib, bt, jbt, ibt)
  CALL CSRToMSR(n, bt, jbt, ibt, m, jm, b, iwk)
  m(1:n) = 1/m(1:n)
  CALL MSCLowerSolve(n, sol, rhs, m, jm)
  CALL near(sol, x, 'MSCLowerSolve')
  CALL to_csr(up, b, jb, ib)
  rhs = MATMUL(up(1:n, 1:n), x)
  CALL CSRToMSR(n, b, jb, ib, m, jm, bt, iwk)
  m(1:n) = 1/m(1:n)
  CALL MSRUpperSolve(n, sol, rhs, m, jm)
  CALL near(sol, x, 'MSRUpperSolve')
  CALL CSRToCSC(n, 1, 1, b, jb, ib, bt, jbt, ibt)
  CALL CSRToMSR(n, bt, jbt, ibt, m, jm, b, iwk)
  m(1:n) = 1/m(1:n)
  CALL MSCUpperSolve(n, sol, rhs, m, jm)
  CALL near(sol, x, 'MSCUpperSolve')
END SUBROUTINE test_triangular

SUBROUTINE test_unary()
  REAL(DFP) :: b(cap), c(cap), diag(n), ref(ld, n)
  INTEGER(I4B) :: jb(cap), ib(n + 1), jc(cap), ic(n + 1), iw(cap), idiag(n), &
    nr, &
    nc, nlen, ierr, k, i
  LOGICAL(LGT) :: lw(n)
  INTEGER(I4B) :: ncol
  ! CSRGetSubmatrix: rows 2..5, columns 3..6.
  CALL CSRGetSubmatrix(1, 2, 5, 3, 6, a, ja, ia, nr, nc, b, jb, ib)
  CALL require(nr .EQ. 4 .AND. nc .EQ. 4, 'CSRGetSubmatrix dimensions')
  CALL same(nr, nc, b, jb, ib, dmat(2:5, 3:6), 'CSRGetSubmatrix')
  ! CSRSort: reverse every row, then sort back.
  b(1:ia(n + 1) - 1) = a(1:ia(n + 1) - 1)
  jb(1:ia(n + 1) - 1) = ja(1:ia(n + 1) - 1)
  DO i = 1, n
    b(ia(i):ia(i + 1) - 1) = b(ia(i + 1) - 1:ia(i):-1)
    jb(ia(i):ia(i + 1) - 1) = jb(ia(i + 1) - 1:ia(i):-1)
  END DO
  CALL CSRSort(n, b, jb, ia, .TRUE.)
  CALL require(ALL(jb(1:ia(n + 1) - 1) .EQ. ja(1:ia(n + 1) - 1)), &
    'CSRSort columns')
  CALL near(b(1:ia(n + 1) - 1), a(1:ia(n + 1) - 1), 'CSRSort values')
  ! CSRCopy and MSRCopy
  CALL CSRCopy(n, a, ja, ia, b, jb, ib, 1, 1)
  CALL same(n, n, b, jb, ib, dmat, 'CSRCopy')
  CALL CSRToMSR(n, a, ja, ia, b, jb, c, iw)
  CALL MSRCopy(n, b, jb, c, jc, 1)
  CALL MSRToCSR(n, c, jc, b, jb, ib, diag, iw)
  CALL same(n, n, b, jb, ib, dmat, 'MSRCopy')
  ! CSRGetDiagonal, CSRGetDiagonalPositions, CSRGetRowMaxAbs
  CALL CSRGetDiagonal(n, n, 0, a, ja, ia, nlen, diag, idiag, 1)
  CALL near(diag, [[(dmat(i, i + 1), i=1, n - 1)], 0.0_DFP], &
    'CSRGetDiagonal superdiagonal')
  CALL CSRGetDiagonalPositions(n, ja, ia, idiag)
  CALL near([(a(idiag(i)), i=1, n)], [(dmat(i, i), i=1, n)], &
    'CSRGetDiagonalPositions')
  CALL CSRGetRowMaxAbs(n, a, ja, ia, diag)
  CALL near(diag, [(SIGN(MAXVAL(ABS(dmat(i, 1:n))), dmat(i, i)), i=1, n)], &
    'CSRGetRowMaxAbs')
  ! CSRGetUpper
  CALL CSRGetUpper(n, a, ja, ia, b, jb, ib)
  ref = 0
  DO k = 1, n
    ref(1:k, k) = dmat(1:k, k)
  END DO
  CALL same(n, n, b, jb, ib, ref, 'CSRGetUpper')
  ! CSRApplyMask: keep the entries of A on the pattern of the symmetric
  ! matrix S.
  CALL CSRApplyMask(n, n, a, ja, ia, js, is, c, jc, ic, lw, cap, ierr)
  CALL require(ierr .EQ. 0, 'CSRApplyMask')
  CALL same(n, n, c, jc, ic, MERGE(dmat, 0.0_DFP, smat .NE. 0), &
    'CSRApplyMask values')
  ! CSRTransposeInPlace
  b(1:ia(n + 1) - 1) = a(1:ia(n + 1) - 1)
  jb(1:ia(n + 1) - 1) = ja(1:ia(n + 1) - 1)
  ib = ia
  ncol = n
  CALL CSRTransposeInPlace(n, ncol, b, jb, ib, iw, ierr)
  CALL require(ierr .EQ. 0, 'CSRTransposeInPlace')
  CALL same(n, n, b, jb, ib, TRANSPOSE(dmat(1:n, 1:n)), &
    'CSRTransposeInPlace values')
  ! CSRAddBlock: add S into A at block position (1,1).
  CALL CSRAddBlock(n, n, a, ja, ia, 1, 1, 1, n, n, s, js, is, nr, nc, c, jc, &
    ic, cap, ierr)
  CALL require(ierr .EQ. 0 .AND. nr .EQ. n .AND. nc .EQ. n, 'CSRAddBlock')
  CALL same(n, n, c, jc, ic, dmat + smat, 'CSRAddBlock values')
  ! CSRGetDiagonal with job=1 removes the extracted diagonal from the matrix.
  CALL CSRCopy(n, a, ja, ia, b, jb, ib, 1, 1)
  CALL CSRGetDiagonal(n, n, 1, b, jb, ib, nlen, diag, idiag, 0)
  CALL near(diag, [(dmat(i, i), i=1, n)], 'CSRGetDiagonal main diagonal')
  ref = dmat
  DO i = 1, n
    ref(i, i) = 0
  END DO
  CALL same(n, n, b, jb, ib, ref, 'CSRGetDiagonal removal')
END SUBROUTINE test_unary

! Empty rows, rectangular matrices, missing elements, and `ierr` on success.
SUBROUTINE test_unary_edge_cases()
  INTEGER(I4B), PARAMETER :: untouched = -99
  REAL(DFP) :: ref(ld, n), b(cap), c(cap), v(4), d(5), msr(7)
  INTEGER(I4B) :: jb(cap), ib(n + 1), jc(cap), ic(n + 1), jmsr(7), ptr(n)
  INTEGER(I4B) :: iwk(n + 1), kvst(n + 1), i, j, k, job, iadd, ierr, ncol, nb

  ! Row 3 is empty, and the rows have different first and last columns.
  ref = 0
  ref(1, 1) = 100
  ref(2, 2:3) = [22.0_DFP, 23.0_DFP]
  ref(4, 4) = -4
  ref(5, 1:5) = 1
  ref(5, 5) = -2
  ref(6, 2) = 5
  CALL to_csr(ref, b, jb, ib)
  DO i = 1, n
    DO j = 1, n
      DO k = 0, 1
        v(1) = CSRGetElement(i, j, b, jb, ib, iadd, k .EQ. 1)
        CALL near(v(1:1), ref(i:i, j), 'CSRGetElement value')
        CALL require((iadd .EQ. 0) .EQV. (ref(i, j) .EQ. 0), &
          'CSRGetElement position')
      END DO
    END DO
  END DO
  CALL CSRGetRowMaxAbs(n, b, jb, ib, c)
  CALL near(c(1:n), [100.0_DFP, 23.0_DFP, 0.0_DFP, -4.0_DFP, &
    -2.0_DFP, 5.0_DFP], 'CSRGetRowMaxAbs rows')
  CALL CSRGetUpperStart(n, jb, ib, ptr)
  CALL require(ALL(ptr .EQ. [1, 2, 0, 4, 9, 0]), 'CSRGetUpperStart empty row')
  c(1:n) = [2.0_DFP, 4.0_DFP, 0.0_DFP, 8.0_DFP, 1.0_DFP, &
    5.0_DFP]
  CALL CSRDivideRows(n, b, jb, ib, c, 0)
  CALL near(b(1:4), [50.0_DFP, 5.5_DFP, 5.75_DFP, -0.5_DFP], &
    'CSRDivideRows with given divisors')

  ! Row 1 is empty, and later row 2.
  DO job = 2, 3
    v = 1
    jb(1:3) = [2, 3, 2]
    ib(1:4) = [1, 1, 2, 4]
    CALL CSRCleanUp(job, 1, 3, v, jb, ib, ptr, iwk)
    CALL require(ALL(ptr(1:3) .EQ. [1, 1, 3]), 'CSRCleanUp empty first row')
    jb(1:3) = [1, 3, 3]
    ib(1:4) = [1, 3, 3, 4]
    CALL CSRCleanUp(job, 1, 3, v, jb, ib, ptr, iwk)
    CALL require(ALL(ptr(1:3) .EQ. [1, 3, 3]), 'CSRCleanUp empty middle row')
  END DO

  ! The diagonal is 1, 2, 3, and row 2 has the elements 5 and 0.1.
  msr = [1.0_DFP, 2.0_DFP, 3.0_DFP, 0.0_DFP, 5.0_DFP, &
    0.1_DFP, 0.0_DFP]
  jmsr = [5, 5, 7, 7, 1, 3, 0]
  b = untouched
  ierr = untouched
  CALL MSRFilter(3, 1, 1.0_DFP, msr, jmsr, b, jb, cap, ierr)
  CALL require(ierr .EQ. 0, 'MSRFilter status')
  CALL near(b(1:3), msr(1:3), 'MSRFilter diagonal')
  CALL near(b(5:5), msr(5:5), 'MSRFilter element')
  CALL require(ALL(jb(1:5) .EQ. [5, 5, 6, 6, 1]), 'MSRFilter structure')
  ierr = untouched
  CALL CSRFilter(n, 1, 0.0_DFP, a, ja, ia, b, jb, ib, cap, ierr)
  CALL require(ierr .EQ. 0, 'filter status')

  ! 2 x 5 matrix with elements in all columns, and its transpose.
  ref = 0
  ref(1, [1, 3, 5]) = [3.0_DFP, 1.0_DFP, 2.0_DFP]
  ref(2, [2, 3, 4]) = [4.0_DFP, -3.0_DFP, 5.0_DFP]
  CALL to_csr(ref, b, jb, ib)
  d = untouched
  CALL CSRGetColumnNorms(2, 1, b, jb, ib, d)
  CALL near(d, [3.0_DFP, 4.0_DFP, 4.0_DFP, 5.0_DFP, &
    2.0_DFP], 'CSRGetColumnNorms wide')
  d = untouched
  CALL CSRGetColumnNorms(2, 2, b, jb, ib, d)
  CALL near(d, [3.0_DFP, 4.0_DFP, SQRT(10.0_DFP), 5.0_DFP, &
    2.0_DFP], 'CSRGetColumnNorms wide 2-norm')
  CALL CSRNormalizeColumns(2, 1, 1, b, jb, ib, d, c, jc, ic, ierr)
  CALL require(ierr .EQ. 0, 'CSRNormalizeColumns wide status')
  DO j = 1, 5
    ref(1:2, j) = ref(1:2, j)/SUM(ABS(ref(1:2, j)))
  END DO
  CALL same(2, 5, c, jc, ic, ref, 'CSRNormalizeColumns wide')

  iwk = 0
  CALL CSRGetBlockColumns(n, ia, ja, nb, kvst, iwk)
  CALL require(ALL(iwk .EQ. 0), 'CSRGetBlockColumns clears the work array')

  ! No nonzeros.
  ncol = 3
  v = untouched
  jb(1) = untouched
  ib = 1
  iwk = untouched
  CALL CSRTransposeInPlace(3, ncol, v(1:0), jb(1:0), ib, iwk(1:0), ierr)
  CALL require(ierr .EQ. 0 .AND. ncol .EQ. 0 .AND. ib(1) .EQ. 1, &
    'CSRTransposeInPlace without nonzeros')
  jb(1) = untouched
  CALL CSRTransposeInPlace(3, ncol, v, jb, ib, iwk, ierr)
  CALL require(jb(1) .EQ. untouched .AND. v(1) .EQ. untouched .AND. &
    iwk(1) .EQ. untouched, 'CSRTransposeInPlace leaves the arrays')
END SUBROUTINE test_unary_edge_cases

! Add a 2 x 2 matrix at each position of a 4 x 4 matrix. The result arrays
! have the exact size, and ib is followed by other values.
SUBROUTINE test_addblk_edge_cases()
  REAL(DFP) :: ref(ld, n), sum_(ld, n), b(cap), c(cap), v(8)
  INTEGER(I4B) :: jb(cap), ib(n + 1), jc(cap), ic(n + 1), jv(8), iv(4)
  INTEGER(I4B) :: i, j, nr, nc, nnz, ierr
  v = 7
  v(1:3) = [1.0_DFP, 2.0_DFP, 3.0_DFP]
  jv = 1
  jv(1:3) = [1, 2, 2]
  iv = [1, 3, 4, 9]
  ref = 0
  DO i = 1, 4
    ref(i, i) = 10*i
  END DO
  CALL to_csr(ref, b, jb, ib)
  DO i = 1, 5
    DO j = 1, 5
      sum_ = ref
      sum_(i, j:j + 1) = sum_(i, j:j + 1) + v(1:2)
      sum_(i + 1, j + 1) = sum_(i + 1, j + 1) + v(3)
      nnz = COUNT(sum_ .NE. 0)
      CALL CSRAddBlock(4, 4, b, jb, ib, i, j, 1, 2, 2, v, jv, iv, nr, nc, c, &
        jc, ic, nnz, ierr)
      CALL require(ierr .EQ. 0, 'CSRAddBlock exact size')
      CALL require(ic(nr + 1) .EQ. nnz + 1, 'CSRAddBlock count')
      CALL same(nr, nc, c, jc, ic, sum_, 'CSRAddBlock position')
      CALL CSRAddBlock(4, 4, b, jb, ib, i, j, 1, 2, 2, v, jv, iv, nr, nc, c, &
        jc, ic, nnz - 1, ierr)
      CALL require(ierr .EQ. nr, 'CSRAddBlock too small')
    END DO
  END DO
END SUBROUTINE test_addblk_edge_cases

! Fill limits, exact array sizes and missing diagonal elements.
SUBROUTINE test_ilut_edge_cases()
  INTEGER(I4B), PARAMETER :: m = 5
  REAL(DFP) :: ref(ld, n), b(cap), alu(cap), w(2*n), largest(0:4)
  INTEGER(I4B) :: jb(cap), ib(n + 1), jc(cap), jlu(cap), ju(n), jw(3*n), &
    ip(2*n)
  INTEGER(I4B) :: levs(cap), k, nz, ierr
  largest = [0.0_DFP, 9.0_DFP, 14.0_DFP, 17.0_DFP, 19.0_DFP]
  ! Row 1 of U is row 1 of the matrix: keep its largest elements.
  ref = 0
  DO k = 1, m
    ref(k, k) = 1
  END DO
  ref(1, 2:5) = [2.0_DFP, 9.0_DFP, 5.0_DFP, 3.0_DFP]
  CALL DenseToCSR(m, m, cap, ref, ld, b, jb, ib, ierr)
  DO k = 0, 4
    CALL ILUT(m, b, jb, ib, k, 0.0_DFP, alu, jlu, ju, cap, w, jw, ierr)
    CALL require(ierr .EQ. 0 .AND. jlu(2) - ju(1) .EQ. k, 'ILUT U count')
    CALL near([SUM(alu(ju(1):jlu(2) - 1))], largest(k:k), 'ILUT U largest')
    jc = jb
    CALL ILUTP(m, b, jc, ib, k, 0.0_DFP, 0.0_DFP, m, alu, jlu, ju, &
      cap, w, jw, ip, ierr)
    CALL require(ierr .EQ. 0 .AND. jlu(2) - ju(1) .EQ. k, 'ILUTP U count')
    CALL near([SUM(alu(ju(1):jlu(2) - 1))], largest(k:k), 'ILUTP U largest')
  END DO
  ! The last stored elements are in U, because row 5 has only a diagonal.
  ref(4, 5) = 7
  CALL DenseToCSR(m, m, cap, ref, ld, b, jb, ib, ierr)
  nz = m + 1 + 5
  DO k = -1, 0
    CALL ILUT(m, b, jb, ib, m, 0.0_DFP, alu, jlu, ju, nz + k, w, jw, ierr)
    CALL require(ierr .EQ. 3*k, 'ILUT exact size')
    jc = jb
    CALL ILUTP(m, b, jc, ib, m, 0.0_DFP, 0.0_DFP, m, alu, jlu, ju, &
      nz + k, w, jw, ip, ierr)
    CALL require(ierr .EQ. 3*k, 'ILUTP exact size')
  END DO
  ! ILUK drops the fill-in element (5, 4) of L, then (4, 5) of U, after it
  ! has stored the last element.
  ref = 0
  DO k = 1, m
    ref(k, k) = 2
  END DO
  ref(1, 4) = 1
  ref(5, 1) = 1
  CALL DenseToCSR(m, m, cap, ref, ld, b, jb, ib, ierr)
  DO k = -1, 0
    CALL ILUK(m, b, jb, ib, 0, alu, jlu, ju, levs, m + 3 + k, w, jw, ierr)
    CALL require(ierr .EQ. 2*k, 'ILUK exact size of L')
  END DO
  CALL CSRToCSC(m, 1, 1, b, jb, ib, alu, jlu, jw)
  CALL ILUK(m, alu(1:7), jlu(1:7), jw(1:6), 0, b, jb, ju, levs, m + 3, w, &
    jc, ierr)
  CALL require(ierr .EQ. 0, 'ILUK exact size of U')
  ! Row 2 has no diagonal element.
  b(1:4) = [2.0_DFP, 1.0_DFP, 1.0_DFP, 3.0_DFP]
  jb(1:4) = [1, 1, 3, 3]
  ib(1:4) = [1, 2, 4, 5]
  ju = 5
  alu = 7
  CALL ILU0(3, b, jb, ib, alu, jlu, ju, jw, ierr)
  CALL require(ierr .EQ. 2, 'ILU0 missing diagonal')
  ju = 5
  alu = 7
  CALL MILU0(3, b, jb, ib, alu, jlu, ju, jw, ierr)
  CALL require(ierr .EQ. 2, 'MILU0 missing diagonal')
END SUBROUTINE test_ilut_edge_cases

! Subspace limit, singular matrices and the iteration limit, without a
! preconditioner.
SUBROUTINE test_pgmres_edge_cases()
  INTEGER(I4B), PARAMETER :: m = 8
  REAL(DFP) :: b(m), rhs(m), sol(m), vv(m, m + 1), alu(m)
  INTEGER(I4B) :: jb(m), ib(m + 1), jlu(m + 1), ju(m)
  INTEGER(I4B), PARAMETER :: unit = 20
  INTEGER(I4B) :: i, im, maxits, ierr, ios, lines
  alu = 1
  ! im is too large.
  jlu = m + 2
  ju = m + 2
  b = 1
  jb = [(1 + MOD(i, m), i=1, m)]
  ib = [(i, i=1, m + 1)]
  rhs = [(MERGE(1, 0, i .EQ. 1), i=1, m)]
  sol = 5
  CALL ILUGMRES(m, 51, rhs, sol, vv, 1.0e-8_DFP, 60, 0, b, jb, ib, alu, &
    jlu, ju, ierr)
  CALL require(ierr .EQ. -2 .AND. ALL(sol .EQ. 5), 'ILUGMRES im limit')
  ! The cyclic shift needs m iterations, so maxits stops it.
  DO im = 2, m
    DO maxits = 1, m - 1
      ! ILUGMRES prints only to a positive unit, so newunit does not work.
      OPEN (unit=unit, status='scratch', form='formatted')
      rhs = [(MERGE(1, 0, i .EQ. 1), i=1, m)]
      sol = 0
      CALL ILUGMRES(m, im, rhs, sol, vv, 1.0e-8_DFP, maxits, unit, b, jb, &
        ib, alu, jlu, ju, ierr)
      CALL require(ierr .EQ. 1, 'ILUGMRES maxits status')
      REWIND (unit)
      lines = 0
      DO
        READ (unit, *, iostat=ios)
        IF (ios .NE. 0) EXIT
        lines = lines + 1
      END DO
      CLOSE (unit)
      CALL require(lines .EQ. maxits + 1, 'ILUGMRES maxits count')
    END DO
  END DO
  rhs = [(MERGE(1, 0, i .EQ. 1), i=1, m)]
  sol = 0
  CALL ILUGMRES(m, m, rhs, sol, vv, 1.0e-8_DFP, m, 0, b, jb, ib, alu, &
    jlu, ju, ierr)
  CALL require(ierr .EQ. 0, 'ILUGMRES converges at maxits')
  CALL near(sol, [(MERGE(1.0_DFP, 0.0_DFP, i .EQ. 2), i=1, m)], &
    'ILUGMRES shift solution')
  ! A = [0 1; 0 0] is singular.
  ib(1:3) = [1, 2, 2]
  jb(1) = 2
  rhs(1:2) = [1.0_DFP, 0.0_DFP]
  sol(1:2) = 0
  CALL ILUGMRES(2, 2, rhs, sol, vv, 1.0e-8_DFP, 9, 0, b, jb, ib, alu, &
    [4, 4, 4], [4, 4], ierr)
  CALL require(ierr .EQ. -3, 'ILUGMRES singular, first step')
  CALL near(sol(1:2), [0.0_DFP, 0.0_DFP], 'ILUGMRES keeps the guess')
  rhs(1:2) = 1
  CALL ILUGMRES(2, 2, rhs, sol, vv, 1.0e-8_DFP, 9, 0, b, jb, ib, alu, &
    [4, 4, 4], [4, 4], ierr)
  CALL require(ierr .EQ. -3, 'ILUGMRES singular, second step')
  CALL near(sol(1:2), [1.0_DFP, 1.0_DFP], 'ILUGMRES last solution')
END SUBROUTINE test_pgmres_edge_cases

SUBROUTINE test_permutations()
  INTEGER(I4B) :: perm(n)
  REAL(DFP) :: b(cap), ref(ld, n), v(n)
  INTEGER(I4B) :: jb(cap), ib(n + 1), iv(n), i, j
  perm = [3, 1, 6, 2, 5, 4]
  ! CSRPermuteRows: row i of A becomes row perm(i) of B.
  CALL CSRPermuteRows(n, a, ja, ia, b, jb, ib, perm, 1)
  ref = 0
  DO i = 1, n
    ref(perm(i), 1:n) = dmat(i, 1:n)
  END DO
  CALL same(n, n, b, jb, ib, ref, 'CSRPermuteRows')
  ! CSRPermuteColumns: column j of A becomes column perm(j) of B.
  CALL CSRPermuteColumns(n, a, ja, ia, b, jb, ib, perm, 1)
  ref = 0
  DO j = 1, n
    ref(1:n, perm(j)) = dmat(1:n, j)
  END DO
  CALL same(n, n, b, jb, ib, ref, 'CSRPermuteColumns')
  ! CSRPermute with job=3 applies the same permutation to rows and columns.
  CALL CSRPermute(n, a, ja, ia, b, jb, ib, perm, perm, 3)
  ref = 0
  DO j = 1, n
    DO i = 1, n
      ref(perm(i), perm(j)) = dmat(i, j)
    END DO
  END DO
  CALL same(n, n, b, jb, ib, ref, 'CSRPermute')
  v = x
  CALL PermuteRealVector(n, v, perm)
  CALL near([(v(perm(i)), i=1, n)], x, 'PermuteRealVector')
  iv = [(10*i, i=1, n)]
  CALL PermuteIntVector(n, iv, perm)
  CALL require(ALL([(iv(perm(i)), i=1, n)] .EQ. [(10*i, i=1, n)]), &
    'PermuteIntVector')
END SUBROUTINE test_permutations

SUBROUTINE test_scaling()
  REAL(DFP) :: b(cap), diag(n), ref(ld, n), d(n)
  INTEGER(I4B) :: jb(cap), ib(n + 1), i, ierr
  CALL CSRGetRowNorms(n, 1, a, ia, diag)
  CALL near(diag, [(SUM(ABS(dmat(i, 1:n))), i=1, n)], 'CSRGetRowNorms 1-norm')
  CALL CSRGetColumnNorms(n, 0, a, ja, ia, diag)
  CALL near(diag, [(MAXVAL(ABS(dmat(1:n, i))), i=1, n)], &
    'CSRGetColumnNorms max-norm')
  CALL CSRNormalizeRows(n, 1, 2, a, ja, ia, diag, b, jb, ib, ierr)
  CALL require(ierr .EQ. 0, 'CSRNormalizeRows')
  ref = 0
  DO i = 1, n
    ref(i, 1:n) = dmat(i, 1:n)/SQRT(SUM(dmat(i, 1:n)**2))
  END DO
  CALL same(n, n, b, jb, ib, ref, 'CSRNormalizeRows 2-norm rows')
  CALL CSRNormalizeColumns(n, 1, 2, a, ja, ia, diag, b, jb, ib, ierr)
  CALL require(ierr .EQ. 0, 'CSRNormalizeColumns')
  DO i = 1, n
    ref(1:n, i) = dmat(1:n, i)/SQRT(SUM(dmat(1:n, i)**2))
  END DO
  CALL same(n, n, b, jb, ib, ref, 'CSRNormalizeColumns 2-norm columns')
  d = [(REAL(i, DFP), i=1, n)]
  CALL CSRScaleRows(n, 1, a, ja, ia, d, b, jb, ib)
  DO i = 1, n
    ref(i, 1:n) = d(i)*dmat(i, 1:n)
  END DO
  CALL same(n, n, b, jb, ib, ref, 'CSRScaleRows')
  CALL CSRScaleColumns(n, 1, a, ja, ia, d, b, jb, ib)
  DO i = 1, n
    ref(1:n, i) = d(i)*dmat(1:n, i)
  END DO
  CALL same(n, n, b, jb, ib, ref, 'CSRScaleColumns')
END SUBROUTINE test_scaling

SUBROUTINE test_sums()
  REAL(DFP) :: c(cap), b(cap), ref(ld, n), d(n), alpha
  INTEGER(I4B) :: jc(cap), ic(n + 1), jb(cap), ib(n + 1), iw(cap), ndegr(n), &
    nnz, &
    ierr, i
  CALL CSRAdd(n, n, 1, a, ja, ia, s, js, is, c, jc, ic, cap, iw, ierr)
  CALL require(ierr .EQ. 0, 'CSRAdd')
  CALL same(n, n, c, jc, ic, dmat + smat, 'CSRAdd values')
  CALL CSRAddSorted(n, n, 1, a, ja, ia, s, js, is, c, jc, ic, cap, ierr)
  CALL require(ierr .EQ. 0, 'CSRAddSorted')
  CALL same(n, n, c, jc, ic, dmat + smat, 'CSRAddSorted values')
  alpha = -0.5_DFP
  CALL CSRAddScaledSorted(n, n, a, ja, ia, alpha, s, js, is, c, jc, ic, cap, &
    ierr)
  CALL require(ierr .EQ. 0, 'CSRAddScaledSorted')
  CALL same(n, n, c, jc, ic, dmat + alpha*smat, 'CSRAddScaledSorted values')
  CALL CSRAddTranspose(n, n, 1, a, ja, ia, a, ja, ia, c, jc, ic, cap, iw, &
    ierr)
  CALL require(ierr .EQ. 0, 'CSRAddTranspose sum')
  CALL same(n, n, c, jc, ic, dmat + TRANSPOSE(dmat), &
    'CSRAddTranspose A+transp(A)')
  CALL CSRAddTranspose(n, n, -1, a, ja, ia, s, js, is, c, jc, ic, cap, iw, &
    ierr)
  CALL require(ierr .EQ. 0, 'CSRAddTranspose difference')
  CALL same(n, n, c, jc, ic, dmat - TRANSPOSE(smat), &
    'CSRAddTranspose A-transp(B)')
  CALL CSRAddScaledTranspose(n, n, a, ja, ia, alpha, a, ja, ia, c, jc, ic, &
    cap, iw, ierr)
  CALL require(ierr .EQ. 0, 'CSRAddScaledTranspose')
  CALL same(n, n, c, jc, ic, dmat + alpha*TRANSPOSE(dmat), &
    'CSRAddScaledTranspose values')
  d = [(REAL(i, DFP), i=1, n)]
  CALL CSRAddDiagonal(n, 1, a, ja, ia, d, b, jb, ib, iw)
  ref = dmat
  DO i = 1, n
    ref(i, i) = ref(i, i) + d(i)
  END DO
  CALL same(n, n, b, jb, ib, ref, 'CSRAddDiagonal')
  CALL CSRCopy(n, a, ja, ia, b, jb, ib, 1, 1)
  CALL CSRShiftDiagonal(n, b, jb, ib, 2.0_DFP, iw)
  ref = dmat
  DO i = 1, n
    ref(i, i) = ref(i, i) + 2
  END DO
  CALL same(n, n, b, jb, ib, ref, 'CSRShiftDiagonal')
  CALL CSRAddCount(n, n, ja, ia, js, is, ndegr, nnz, iw)
  CALL CSRAdd(n, n, 0, a, ja, ia, s, js, is, c, jc, ic, cap, iw, ierr)
  CALL require(nnz .EQ. ic(n + 1) - 1 .AND. ALL(ndegr .EQ. ic(2:) - ic(:n)), &
    'CSRAddCount')
  CALL CSRMatMulCount(n, n, n, ja, ia, js, is, ndegr, nnz, iw)
  CALL CSRMatMul(n, n, 0, a, ja, ia, s, js, is, c, jc, ic, cap, iw, ierr)
  CALL require(nnz .EQ. ic(n + 1) - 1 .AND. ALL(ndegr .EQ. ic(2:) - ic(:n)), &
    'CSRMatMulCount')
END SUBROUTINE test_sums

! CSRAddTranspose and CSRAddScaledTranspose for all shapes up to 6 x 6, with
! empty, sparse and denser matrices B.
SUBROUTINE test_transpose_sums()
  REAL(DFP) :: left(ld, n), right(ld, n), ref(ld, n)
  REAL(DFP) :: b(cap), c(cap), e(cap)
  INTEGER(I4B) :: jb(cap), ib(n + 1), jc(cap), ic(cap), je(cap), ie(n + 1), &
    iw(cap)
  INTEGER(I4B) :: nr, nc, fill, i, j, ierr, job
  DO nr = 1, n
    DO nc = 1, n
      DO fill = 0, 3
        left = 0
        right = 0
        DO j = 1, n
          DO i = 1, n
            IF (i .LE. nr .AND. j .LE. nc .AND. MOD(i + 2*j, 3) .EQ. 0) &
              left(i, j) = i + 10*j
            IF (i .LE. nc .AND. j .LE. nr .AND. MOD(i*j + i, 4) .LT. fill) &
              right(i, j) = 100*i + j
          END DO
        END DO
        CALL DenseToCSR(nr, nc, cap, left, ld, b, jb, ib, ierr)
        CALL DenseToCSR(nc, nr, cap, right, ld, e, je, ie, ierr)
        DO job = -1, 1, 2
          CALL CSRAddTranspose(nr, nc, job, b, jb, ib, e, je, ie, c, jc, ic, &
            cap, iw, ierr)
          CALL require(ierr .EQ. 0, 'CSRAddTranspose shapes')
          ref = 0
          ref(1:nr, 1:nc) = left(1:nr, 1:nc) &
            + job*TRANSPOSE(right(1:nc, 1:nr))
          CALL same(nr, nc, c, jc, ic, ref, 'CSRAddTranspose shapes values')
        END DO
        CALL CSRAddScaledTranspose(nr, nc, b, jb, ib, 2.0_DFP, e, je, ie, &
          c, jc, ic, cap, iw, ierr)
        CALL require(ierr .EQ. 0, 'CSRAddScaledTranspose shapes')
        ref = 0
        ref(1:nr, 1:nc) = left(1:nr, 1:nc) + 2*TRANSPOSE(right(1:nc, 1:nr))
        CALL same(nr, nc, c, jc, ic, ref, &
          'CSRAddScaledTranspose shapes values')
      END DO
    END DO
  END DO
END SUBROUTINE test_transpose_sums

! Empty rows, exact array sizes, missing diagonal elements and a
! rectangular matrix.
SUBROUTINE test_sum_edge_cases()
  REAL(DFP) :: v(2), w(2), c(cap), b(cap), ref(ld, n), d(3)
  INTEGER(I4B) :: jv(2), iv(4), jw(2), iwp(4), jc(cap), ic(4), jb(cap), ib(4)
  INTEGER(I4B) :: iw(3)
  INTEGER(I4B) :: ierr, i
  ! Row 2 is empty in both matrices; the sum has 3 nonzeros.
  v = [1.0_DFP, 2.0_DFP]
  jv = [1, 3]
  iv = [1, 2, 2, 3]
  w = [10.0_DFP, 20.0_DFP]
  jw = [2, 3]
  iwp = iv
  ref = 0
  ref(1, 1) = 1
  ref(1, 2) = 10
  ref(3, 3) = 22
  CALL CSRAddSorted(3, 3, 1, v, jv, iv, w, jw, iwp, c, jc, ic, 3, ierr)
  CALL require(ierr .EQ. 0 .AND. ic(4) .EQ. 4, 'CSRAddSorted empty row')
  CALL same(3, 3, c, jc, ic, ref, 'CSRAddSorted empty row values')
  CALL CSRAddScaledSorted(3, 3, v, jv, iv, 1.0_DFP, w, jw, iwp, c, jc, &
    ic, 3, ierr)
  CALL require(ierr .EQ. 0 .AND. ic(4) .EQ. 4, &
    'CSRAddScaledSorted exact size')
  CALL same(3, 3, c, jc, ic, ref, 'CSRAddScaledSorted exact size values')
  CALL CSRAddSorted(3, 3, 1, v, jv, iv, w, jw, iwp, c, jc, ic, 2, ierr)
  CALL require(ierr .EQ. 3, 'CSRAddSorted too small')
  CALL CSRAddScaledSorted(3, 3, v, jv, iv, 1.0_DFP, w, jw, iwp, c, jc, &
    ic, 2, ierr)
  CALL require(ierr .EQ. 3, 'CSRAddScaledSorted too small')
  ! The diagonal elements of rows 1 and 2 are missing from W, not that of 3.
  d = [5.0_DFP, 6.0_DFP, 7.0_DFP]
  ref = 0
  ref(1, 2) = 10
  ref(3, 3) = 20
  DO i = 1, 3
    ref(i, i) = ref(i, i) + d(i)
  END DO
  CALL CSRAddDiagonal(3, 1, w, jw, iwp, d, b, jb, ib, iw)
  CALL same(3, 3, b, jb, ib, ref, 'CSRAddDiagonal inserts')
  CALL require(ALL(jb(iw) .EQ. [1, 2, 3]), 'CSRAddDiagonal positions')
  CALL near(b(iw), [5.0_DFP, 6.0_DFP, 27.0_DFP], &
    'CSRAddDiagonal diagonal')
  b(1:2) = w
  jb(1:2) = jw
  ib = iwp
  CALL CSRShiftDiagonal(3, b, jb, ib, 5.0_DFP, iw)
  CALL require(ALL(jb(iw) .EQ. [1, 2, 3]), 'CSRShiftDiagonal positions')
  CALL near(b(iw), [5.0_DFP, 5.0_DFP, 25.0_DFP], &
    'CSRShiftDiagonal diagonal')
  ! A 1 x 3 matrix needs three column factors.
  CALL CSRScaleColumns(1, 1, v, jv, [1, 3], d, b, jb, ib)
  CALL near(b(1:2), [5.0_DFP, 14.0_DFP], 'CSRScaleColumns wide matrix')
END SUBROUTINE test_sum_edge_cases

SUBROUTINE test_info()
  INTEGER(I4B) :: ml, mu, ml2, mu2, iband, span, i
  REAL(DFP) :: bndav
  CALL CSRGetBandwidth(n, ja, ia, ml, mu, iband, bndav)
  CALL CSRGetLowerUpperBandwidth(n, ja, ia, ml2, mu2)
  CALL require(ml .EQ. ml2 .AND. mu .EQ. mu2, &
    'bandwidth vs CSRGetLowerUpperBandwidth')
  span = 0
  DO i = 1, n
    span = MAX(span, FINDLOC(dmat(i, 1:n) .NE. 0, .TRUE., 1, back=.TRUE. &
                             ) - FINDLOC(dmat(i, 1:n) .NE. 0, .TRUE., 1) + 1)
  END DO
  CALL require(ml .EQ. MAXVAL([(i - FINDLOC(dmat(i, 1:n) .NE. 0, .TRUE., 1), &
    i=1, n)]), 'lower bandwidth')
  CALL require(iband .EQ. span, 'bandwidth row span')
END SUBROUTINE test_info

SUBROUTINE test_info_edge_cases()
  INTEGER(I4B) :: ml, mu, iband, i, k, m(6), nsky, imatch, nd, off(10), &
    unit, total
  INTEGER(I4B) :: jt(16), it(6), dist(9), w(13), kv(13), kb(14), iw(103)
  REAL(DFP) :: av, st, fas, fan, t(16), pct(10)
  CHARACTER(len=80) :: line
  ! Row 1 is (4,1), row 2 is empty, row 4 is (3), and row 5 is empty.
  CALL CSRGetBandwidth(5, [4, 1, 3, 3], [1, 3, 3, 4, 5, 5], ml, mu, iband, av)
  CALL require(ALL([ml, mu, iband] .EQ. [1, 3, 4]), 'bandwidth empty rows')
  CALL near([av], [1.2_DFP], 'average bandwidth')
  ! Lower part 1+1+1+2+1, upper part 1+1+1+4+1.
  CALL CSRToCSC(5, 0, 1, t, [4, 1, 3, 3], [1, 3, 3, 4, 5, 5], t, jt, it)
  CALL CSCGetSkylineSize(5, .FALSE., jt, it, [4, 1, 3, 3], [1, 3, 3, 4, 5, &
    5], nsky)
  CALL require(nsky .EQ. 9, 'skyline empty rows')
  CALL CSCGetSkylineSize(5, .TRUE., jt, it, [4, 1, 3, 3], [1, 3, 3, 4, 5, &
    5], nsky)
  CALL require(nsky .EQ. 6, 'skyline symmetric')
  ! Lower triangle of tridiag(2,3,2) in CSC and in CSR format.
  CALL CSCGetDiagonalDominance(4, .TRUE., .TRUE., &
    [3.0_DFP, 2.0_DFP, 3.0_DFP, 2.0_DFP, 3.0_DFP, &
     2.0_DFP, 3.0_DFP], [1, 2, 2, 3, 3, 4, 4], [1, 3, 5, 7, 8], &
    [3.0_DFP, 2.0_DFP, 3.0_DFP, 2.0_DFP, 3.0_DFP, &
     2.0_DFP, 3.0_DFP], [1, 1, 2, 2, 3, 3, 4], [1, 2, 4, 6, 8], av, st)
  CALL near([av, st], [0.5_DFP, 0.5_DFP], 'symmetric dominance')
  CALL CSCGetRowColumnLengths(4, .TRUE., [1, 2, 2, 3, 3, 4, 4], [1, 3, 5, 7, &
    8], [1, 2, 4, 6, 8], m(1), m(2), m(3), m(4), m(5), m(6))
  CALL require(ALL(m .EQ. [3, 2, 3, 2, 0, 0]), 'symmetric row lengths')
  ! Elements (1,1), (1,2) and (2,2).
  CALL CSRGetSymmetry(2, .FALSE., [1.0_DFP, 1.0_DFP, 1.0_DFP], [1, &
    2, 2], [1, 3, 4], t, jt, it, imatch, av, fas, fan)
  CALL near([av], [2/3.0_DFP], 'relative symmetry')
  it = 1
  CALL CSRGetSymmetry(2, .FALSE., t, jt, [1, 1, 1], t(9:), jt(9:), it, &
    imatch, av, fas, fan)
  CALL near([av, fas, fan], [1.0_DFP, 0.0_DFP, 0.0_DFP], &
    'symmetry of a zero matrix')
  CALL CSRGetDiagonalDistance(2, 0, jt, [1, 1, 1], av, st)
  CALL near([av, st], [0.0_DFP, 0.0_DFP], 'distance of no elements')
  CALL CSCGetAverageColumnLength(3, [1, 2, 3, 5], av, st)
  CALL near([av, st], [4/3.0_DFP, SQRT(2.0_DFP)/3], 'average column')
  ! The bands hold 20, 52, 76, 92 and 100 percent.
  dist = [1, 2, 3, 4, 5, 4, 3, 2, 1]
  m(1:5) = [20, 21, 76, 90, 100]
  DO i = 1, 5
    CALL CSRGetBandPart(5, [1, 6, 11, 16, 21, 26], dist, m(i), k)
    CALL require(k .EQ. i - 1, 'CSRGetBandPart')
  END DO
  dist = 0
  dist(4:5) = [10000000, 30000000]
  CALL CSRGetBandPart(5, [1, 1, 1, 1, 1, 40000001], dist, 80, k)
  CALL require(k .EQ. 1, 'CSRGetBandPart large matrix')
  CALL GetImportantDiagonals(5, 40000000, dist, 0, nd, off, pct)
  CALL require(nd .EQ. 2, 'number of important diagonals')
  CALL require(ALL(off(1:2) .EQ. [0, -1]), 'important diagonals')
  CALL near(pct(1:2), [75.0_DFP, 100.0_DFP], 'diagonal percentages')
  dist = 0
  dist(4:5) = [1, 2]
  CALL GetImportantDiagonals(5, 3, dist, 40, nd, off, pct)
  CALL require(nd .EQ. 1, 'diagonal below the limit')
  CALL near(pct(1:1), [200/3.0_DFP], 'diagonal percentage')
  ! One block of 10 x 10, then blocks of the sizes 1 to 12.
  OPEN (newunit=unit, status='SCRATCH')
  CALL VBRDisplayInfo(1, 1, [1, 11], [1, 11], [1, 2], [1, 101], w, unit)
  kv(1) = 1
  kb(1) = 1
  DO i = 1, 12
    kv(i + 1) = kv(i) + i
    kb(i + 1) = kb(i) + i*i
  END DO
  CALL VBRDisplayInfo(12, 12, kv, kv, [(i, i=1, 13)], kb, iw, unit)
  REWIND (unit)
  total = 0
  DO
    READ (unit, '(A)', iostat=k) line
    IF (k .NE. 0) EXIT
    i = INDEX(line, 'different blocksizes')
    IF (i .EQ. 0) CYCLE
    READ (line(INDEX(line, '=') + 1:INDEX(line, '=') + 11), *) k
    total = 100*total + k
  END DO
  CLOSE (unit)
  CALL require(total .EQ. 112, 'number of block sizes')
END SUBROUTINE test_info_edge_cases

! Independent sets of all graphs with up to 4 nodes. The diagonal is stored in
! every second case.
SUBROUTINE test_independent_sets()
  INTEGER(I4B), PARAMETER :: most = 4, width = 2*(most*most + 1)
  INTEGER(I4B) :: m, graph, which, job, i, j, k, nset, bits
  INTEGER(I4B) :: jg(width), ig(2*most + 2), iord(most), riord(most), iw(most)
  LOGICAL(LGT) :: link(most, most), sym, diagonal
  DO m = 1, most
    DO graph = 0, 2**(m*(m - 1)) - 1
      link = .FALSE.
      bits = 0
      DO i = 1, m
        DO j = 1, m
          IF (i .EQ. j) CYCLE
          link(i, j) = BTEST(graph, bits)
          bits = bits + 1
        END DO
      END DO
      sym = ALL(link .EQV. TRANSPOSE(link))
      DO job = 1, MERGE(4, 2, sym)
        diagonal = MOD(job, 2) .EQ. 0
        ! The rows of the matrix, then the rows of the transposed matrix.
        k = 1
        DO i = 1, m
          ig(i) = k
          DO j = 1, m
            IF (.NOT. (link(i, j) .OR. (i .EQ. j .AND. diagonal))) CYCLE
            jg(k) = j
            k = k + 1
          END DO
        END DO
        ig(m + 1) = k
        DO i = 1, m
          ig(m + 1 + i) = k
          DO j = 1, m
            IF (.NOT. (link(j, i) .OR. (i .EQ. j .AND. diagonal))) CYCLE
            jg(k) = j
            k = k + 1
          END DO
        END DO
        ig(2*m + 2) = k
        DO which = 1, 5
          SELECT CASE (which)
          CASE (1)
            CALL GetIndependentSet(m, jg, ig, nset, iord, riord, job .GT. 2, &
              m + 2)
          CASE (2)
            CALL GetIndependentSetByDegree(m, jg, ig, nset, iord, riord, iw, &
              job .GT. 2, m + 2)
          CASE (3)
            CALL GetIndependentSetMinDegree(m, jg, ig, nset, iord, riord, &
              iw, job .GT. 2, m + 2)
          CASE (4)
            CALL GetIndependentSetVertexCover(m, jg, ig, nset, iord, riord, &
              iw, job .GT. 2, m + 2)
          CASE (5)
            CALL GetIndependentSetRandom(m, jg, ig, nset, iord, riord, &
              job .GT. 2, m + 2)
          END SELECT
          CALL require(nset .GE. 1 .AND. nset .LE. m, 'set size')
          CALL require(ALL(iord(riord(1:m)) .EQ. [(i, i=1, m)]), &
            'set permutation')
          CALL require(.NOT. ANY(link(riord(1:nset), riord(1:nset))), &
            'independent set')
          IF (graph .EQ. 0) CALL require(nset .EQ. m, 'no connections')
        END DO
      END DO
    END DO
  END DO
  INQUIRE (unit=8, opened=sym)
  CALL require(.NOT. sym, 'GetIndependentSetRandom does not write')
  ! The path 1 - 2 - 3 has the set 1, 3 in both forms of the matrix.
  jg(1:8) = [2, 1, 3, 2, 2, 1, 3, 2]
  ig(1:8) = [1, 2, 4, 5, 5, 6, 8, 9]
  CALL GetIndependentSetVertexCover(3, jg, ig, nset, iord, riord, iw, &
    .TRUE., 1)
  CALL require(nset .EQ. 2, 'GetIndependentSetVertexCover symmetric set size')
  CALL GetIndependentSetVertexCover(3, jg, ig, nset, iord, riord, iw, &
    .FALSE., 5)
  CALL require(nset .EQ. 2, 'GetIndependentSetVertexCover set size')
  ! A wrong value of sym must not give an access out of bounds.
  CALL GetIndependentSetVertexCover(2, [2], [1, 2, 2], nset, iord, riord, &
    iw, .TRUE., 1)
  CALL require(nset .EQ. 1, 'GetIndependentSetVertexCover with a wrong sym')
END SUBROUTINE test_independent_sets

! Connected components of all graphs with up to 4 nodes, with and without the
! diagonal, compared with the transitive closure.
SUBROUTINE test_components()
  INTEGER(I4B), PARAMETER :: most = 4, nz = most*most
  INTEGER(I4B) :: m, graph, i, j, k, bits, number, nc, ierr, nb, unit, small
  INTEGER(I4B) :: jg(nz), ig(most + 1), ends(0:most), order(most), marks(most)
  INTEGER(I4B) :: label(most), perm(most), blocks(0:most), work(200)
  INTEGER(I4B) :: jb5(9), ib5(6), perm5(5), blocks5(0:8)
  INTEGER(I4B) :: j12(72), i12(13), p12(12), work12(300)
  REAL(DFP) :: v12(72)
  INTEGER(I4B), ALLOCATABLE :: big(:), ibig(:), jbig(:), pbig(:), bbig(:)
  REAL(DFP) :: v(nz), full(most, most), new(most, most), v5(9)
  REAL(DFP), ALLOCATABLE :: abig(:)
  LOGICAL(LGT) :: link(most, most), path(most, most), diagonal
  CHARACTER(len=120) :: line
  DO m = 1, most
    DO graph = 0, 2**(m*(m - 1) + 1) - 1
      diagonal = BTEST(graph, m*(m - 1))
      full = 0
      bits = 0
      k = 1
      DO i = 1, m
        ig(i) = k
        DO j = 1, m
          link(i, j) = i .EQ. j .AND. diagonal
          IF (i .NE. j) THEN
            link(i, j) = BTEST(graph, bits)
            bits = bits + 1
          END IF
          IF (.NOT. link(i, j)) CYCLE
          jg(k) = j
          v(k) = 10*i + j
          full(i, j) = v(k)
          k = k + 1
        END DO
      END DO
      ig(m + 1) = k
      path(1:m, 1:m) = link(1:m, 1:m) .OR. TRANSPOSE(link(1:m, 1:m))
      DO i = 1, m
        path(i, i) = .TRUE.
      END DO
      DO k = 1, m
        DO i = 1, m
          IF (path(i, k)) path(i, 1:m) = path(i, 1:m) .OR. path(k, 1:m)
        END DO
      END DO
      ! The smallest node is the label. Isolated nodes with a diagonal element
      ! have the label 0.
      DO i = 1, m
        label(i) = FINDLOC(path(i, 1:m), .TRUE., 1)
        IF (diagonal .AND. COUNT(path(i, 1:m)) .EQ. 1) label(i) = 0
      END DO
      number = COUNT([(label(i) .EQ. i, i=1, m)]) + &
        MERGE(1, 0, ANY(label(1:m) .EQ. 0))
      IF (number .GT. 1) THEN
        nc = number - 1
        CALL CSRGetConnectedComponents(m, 0, nc, ends, order, ig, jg, marks, &
          0, ierr)
        CALL require(ierr .EQ. -1, 'too many components')
      END IF
      nc = number
      CALL CSRGetConnectedComponents(m, 0, nc, ends, order, ig, jg, marks, &
        0, ierr)
      CALL require(ierr .EQ. 0 .AND. nc .EQ. number, 'components')
      CALL require(ends(0) .EQ. nc .AND. ends(nc) .EQ. m, 'component ends')
      DO i = 1, m
        DO j = 1, m
          CALL require((marks(i) .EQ. marks(j)) .EQV. &
            (label(i) .EQ. label(j)), 'component marks')
        END DO
        IF (label(i) .EQ. 0) CALL require(marks(i) .EQ. nc, &
          'diagonal rows are last')
      END DO
      DO k = 1, nc
        i = MERGE(0, ends(MAX(k - 1, 0)), k .EQ. 1)
        CALL require(ALL(marks(order(i + 1:ends(k))) .EQ. k), &
          'component order')
      END DO
      ! The permuted matrix.
      nb = 1
      blocks(0:1) = [0, m]
      perm = [1, 2, 3, 4]
      CALL CSRPermuteConnectedComponents(m, nb, number, blocks, 1, perm, v, &
        jg, ig, 0, ierr, work, 200)
      CALL require(ierr .EQ. 0 .AND. nb .EQ. number, &
        'CSRPermuteConnectedComponents blocks')
      CALL require(blocks(nb) .EQ. m, &
        'CSRPermuteConnectedComponents last block')
      new = 0
      DO i = 1, m
        DO k = ig(i), ig(i + 1) - 1
          new(i, jg(k)) = v(k)
          CALL require(COUNT(blocks(1:nb) .LT. i) .EQ. &
            COUNT(blocks(1:nb) .LT. jg(k)), &
              'CSRPermuteConnectedComponents block diagonal')
        END DO
      END DO
      DO i = 1, m
        DO j = 1, m
          CALL require(new(perm(i), perm(j)) .EQ. full(i, j), &
            'CSRPermuteConnectedComponents elements')
        END DO
      END DO
    END DO
  END DO
  ! A block with one element, and a block with two components. The work array
  ! is first too small.
  DO small = 0, 70
    ib5 = [1, 2, 4, 6, 8, 10]
    jb5 = [1, 2, 4, 3, 5, 2, 4, 3, 5]
    v5 = 1
    nb = 2
    blocks5(0:2) = [0, 1, 5]
    perm5 = [1, 2, 3, 4, 5]
    work = -7
    CALL CSRPermuteConnectedComponents(5, nb, 8, blocks5, 1, perm5, v5, jb5, &
      ib5, 0, ierr, work, small)
    CALL require(ALL(work(small + 1:) .EQ. -7), &
      'CSRPermuteConnectedComponents work array')
    IF (ierr .NE. 0) THEN
      CALL require(nb .EQ. 2 .AND. ALL(blocks5(0:2) .EQ. [0, 1, 5]) .AND. &
        ALL(perm5 .EQ. [1, 2, 3, 4, 5]) .AND. &
        ALL(jb5 .EQ. [1, 2, 4, 3, 5, 2, 4, 3, 5]), &
          'CSRPermuteConnectedComponents after an error')
    ELSE
      CALL require(nb .EQ. 3 .AND. ALL(blocks5(0:3) .EQ. [0, 1, 3, 5]), &
        'CSRPermuteConnectedComponents block of one element')
      CALL require(ALL(perm5 .EQ. [1, 2, 4, 3, 5]), &
        'CSRPermuteConnectedComponents permutation')
    END IF
  END DO
  CALL require(ierr .EQ. 0, 'CSRPermuteConnectedComponents with enough space')
  ! Two full components of six nodes. The copy of the matrix needs more space
  ! than the search: 242 integers instead of 58.
  DO small = 56, 243
    k = 1
    DO i = 1, 12
      i12(i) = k
      DO j = 2 - MOD(i, 2), 12, 2
        j12(k) = j
        v12(k) = 100*i + j
        k = k + 1
      END DO
      p12(i) = i
    END DO
    i12(13) = k
    nb = 1
    blocks5(0:1) = [0, 12]
    work12 = -7
    CALL CSRPermuteConnectedComponents(12, nb, 8, blocks5, 1, p12, v12, j12, &
      i12, 0, ierr, work12, small)
    CALL require((ierr .EQ. 0) .EQV. (small .GE. 242), &
      'CSRPermuteConnectedComponents work size')
    CALL require(ALL(work12(small + 1:) .EQ. -7), &
      'CSRPermuteConnectedComponents second work array')
    IF (ierr .NE. 0) THEN
      CALL require(nb .EQ. 1 .AND. ALL(blocks5(0:1) .EQ. [0, 12]) .AND. &
        ALL(p12 .EQ. [(i, i=1, 12)]) .AND. j12(2) .EQ. 3, &
        'CSRPermuteConnectedComponents blocks after an error')
    ELSE
      CALL require(nb .EQ. 2 .AND. ALL(blocks5(0:2) .EQ. [0, 6, 12]), &
        'CSRPermuteConnectedComponents two full components')
    END IF
  END DO
  ! The messages for 1001 components of two nodes.
  m = 2002
  ALLOCATE (ibig(m + 1), jbig(2*m), abig(2*m), pbig(m), bbig(0:m), &
            big(40*m))
  DO i = 1, m
    ibig(i) = 2*i - 1
    jbig(2*i - 1) = 2*((i - 1)/2) + 1
    jbig(2*i) = jbig(2*i - 1) + 1
    pbig(i) = i
  END DO
  ibig(m + 1) = 2*m + 1
  abig = 1
  bbig(0:1) = [0, m]
  nb = 1
  OPEN (unit=41, status='SCRATCH')
  unit = 41
  CALL CSRPermuteConnectedComponents(m, nb, m, bbig, 1, pbig, abig, jbig, &
    ibig, unit, ierr, big, 40*m)
  CALL require(ierr .EQ. 0 .AND. nb .EQ. 1001, &
    'CSRPermuteConnectedComponents large matrix')
  REWIND (unit)
  DO
    READ (unit, '(A)', iostat=k) line
    IF (k .NE. 0) EXIT
    CALL require(INDEX(line(5:), '**') .EQ. 0, &
      'CSRPermuteConnectedComponents messages')
  END DO
  CLOSE (unit)
END SUBROUTINE test_components

! A 3 x 3 matrix with negative and very small elements, and an empty row 3.
SUBROUTINE test_io_edge_cases()
  CHARACTER(len=*), PARAMETER :: name = 'sparsekit_test_io.tmp'
  INTEGER(I4B), PARAMETER :: formats(5) = [2, 4, 16, 104, 205]
  INTEGER(I4B) :: unit, i, k, q, fmt, ierr, m, nnz, job, nrhs, nr, nc
  INTEGER(I4B) :: ja3(4), ia3(4), jt(20), it(20), big(1002)
  REAL(DFP) :: v(4), t(20), rhs(20)
  CHARACTER(len=72) :: title
  CHARACTER(len=8) :: key
  CHARACTER(len=3) :: kind3
  CHARACTER(len=2) :: guess
  CHARACTER(len=200) :: line
  ia3 = [1, 3, 5, 5]
  ja3 = [1, 2, 2, 3]
  v = [1.5_DFP, -2.0_DFP, -0.5_DFP, 4.0_DFP]
  title = 'title'
  key = 'key'
  kind3 = 'RUA'
  guess = 'GX'
  ! CSRWriteText and CSRReadText, with the same variable for the format.
  DO i = 1, 5
    OPEN (newunit=unit, status='SCRATCH')
    fmt = formats(i)
    DO k = 1, 2
      REWIND (unit)
      CALL CSRWriteText(3, v, ja3, ia3, fmt, unit, ierr)
      CALL require(ierr .EQ. 0 .AND. fmt .EQ. formats(i), 'CSRWriteText')
      CALL CSRReadText(3, 4, m, nnz, t, jt, it, unit, ierr)
      CALL require(ierr .EQ. 0 .AND. nnz .EQ. 4, &
        'CSRWriteText negative numbers')
      CALL near(t(1:4), v, 'CSRWriteText values')
    END DO
    CLOSE (unit)
  END DO
  OPEN (newunit=unit, status='SCRATCH')
  CALL CSRWriteText(3, v, ja3, [1, 1, 1, 1], 4, unit, ierr)
  CALL require(ierr .EQ. 0, 'CSRWriteText without elements')
  CALL CSRReadText(3, 4, m, nnz, t, jt, it, unit, ierr)
  CALL require(ierr .EQ. 4 .AND. nnz .EQ. 0, 'CSRReadText without elements')
  CLOSE (unit)
  OPEN (newunit=unit, file=name, status='REPLACE')
  CLOSE (unit)
  OPEN (newunit=unit, file=name, status='OLD', action='READ')
  CALL CSRWriteText(3, v, ja3, ia3, 4, unit, ierr)
  CALL require(ierr .EQ. 1, 'CSRWriteText to a read-only file')
  CLOSE (unit)
  OPEN (newunit=unit, file=name, status='OLD')
  CLOSE (unit, status='DELETE')
  ! CSCWriteHarwellBoeing: pattern only, then the same format twice.
  OPEN (newunit=unit, status='SCRATCH')
  CALL CSCWriteHarwellBoeing(3, 3, v, ja3, ia3, rhs, guess, title, key, &
    kind3, 4, 1, unit)
  REWIND (unit)
  DO i = 1, 4
    READ (unit, '(A)') line
  END DO
  CALL require(line .EQ. '(80I1)          ( 4I1)', &
    'CSCWriteHarwellBoeing pattern header')
  REWIND (unit)
  job = 3
  nrhs = 20
  CALL CSCReadHarwellBoeing(3, 4, job, unit, t, jt, it, rhs, nrhs, guess, &
    nr, nc, nnz, title, key, kind3, ierr)
  CALL require(ierr .EQ. 0 .AND. job .EQ. 1, 'CSCReadHarwellBoeing pattern')
  CALL require(ALL(jt(1:4) .EQ. ja3), 'CSCReadHarwellBoeing pattern indices')
  CLOSE (unit)
  fmt = 104
  DO k = 1, 2
    CALL CSCWriteHarwellBoeing(3, 3, v, ja3, ia3, rhs, guess, title, key, &
      kind3, fmt, 2, 77)
    CLOSE (77, status='DELETE')
    CALL require(fmt .EQ. 104, 'CSCWriteHarwellBoeing keeps ifmt')
  END DO
  ! Right-hand sides with their own format.
  OPEN (newunit=unit, status='SCRATCH')
  WRITE (unit, '(A72,A8)') 'title', 'key'
  WRITE (unit, '(5I14)') 6, 1, 1, 1, 3
  WRITE (unit, '(A3,11X,4I14)') 'RUA', 3, 3, 4, 0
  WRITE (unit, '(2A16,2A20)') '(4I3)', '(4I3)', '(4F8.2)', '(3F5.1)'
  WRITE (unit, '(A3,11X,2I14)') 'FGX', 1, 0
  WRITE (unit, '(4I3)') ia3
  WRITE (unit, '(4I3)') ja3
  WRITE (unit, '(4F8.2)') v
  WRITE (unit, '(3F5.1)') [(REAL(i, DFP), i=1, 9)]
  REWIND (unit)
  job = 3
  nrhs = 20
  CALL CSCReadHarwellBoeing(3, 4, job, unit, t, jt, it, rhs, nrhs, guess, &
    nr, nc, nnz, title, key, kind3, ierr)
  CALL require(ierr .EQ. 0 .AND. job .EQ. 3, &
    'CSCReadHarwellBoeing right-hand sides')
  CALL near(rhs(1:9), [(REAL(i, DFP), i=1, 9)], &
    'CSCReadHarwellBoeing guesses')
  CLOSE (unit)
  ! WriteSMMS and CSRReadSMMS: all digits, large indices and arrays of exact
  ! size.
  v(1) = 1/3.0_DFP
  v(2) = -1.0e-200_DFP/3
  ja3(2) = 1234567
  OPEN (newunit=unit, status='SCRATCH')
  CALL WriteSMMS(3, 1, 3, 0, v, ja3, ia3, unit)
  it = -9
  CALL CSRReadSMMS(3, 4, m, nnz, it, jt, t, unit, ierr)
  CALL require(ierr .EQ. 0 .AND. m .EQ. 3 .AND. nnz .EQ. 4, &
    'CSRReadSMMS size')
  CALL require(ALL(it(1:4) .EQ. ia3), 'CSRReadSMMS empty last row')
  CALL require(ALL(jt(1:4) .EQ. ja3), 'WriteSMMS large index')
  CALL require(ALL(t(1:4) .EQ. v), 'WriteSMMS digits')
  CALL CSRReadSMMS(3, 3, m, nnz, it, jt, t, unit, ierr)
  CALL require(ierr .EQ. 4 .AND. nnz .EQ. 4, 'CSRReadSMMS arrays too small')
  DO i = 1, 2
    REWIND (unit)
    WRITE (unit, *) 3
    WRITE (unit, *) 2, 1, 1.0
    WRITE (unit, *) MERGE(4, 1, i .EQ. 1), 1, 1.0
    CALL CSRReadSMMS(3, 9, m, nnz, it, jt, t, unit, ierr)
    CALL require(ierr .EQ. MERGE(6, 5, i .EQ. 1), 'CSRReadSMMS wrong row')
  END DO
  CLOSE (unit)
  ! Large numbers in CSRDisplay and PlotPic, and a matrix with one element.
  big = 1
  jt = 123456789
  t = 1
  OPEN (newunit=unit, status='SCRATCH')
  DO i = 1, 9, 8
    big(1002) = 1 + i
    CALL CSRDisplay(1001, 1001, .TRUE., t, jt, big, unit)
    CALL CSRDisplay(1001, 1001, .FALSE., t, jt, big, unit)
  END DO
  CALL PlotPic(100000, 1, 1, [1], [1, 2], title, key, kind3, 10, unit)
  CALL PlotPic(1, 1, 0, [1], [1, 2], title, key, kind3, 0, unit)
  REWIND (unit)
  q = 0
  DO
    READ (unit, '(A)', iostat=k) line
    IF (k .NE. 0) EXIT
    CALL require(INDEX(line, 'NaN') + INDEX(line, '***') .EQ. 0, &
      'numbers in CSRDisplay and PlotPic')
    IF (INDEX(line, '123456789') .GT. 0) q = q + 1
  END DO
  CALL require(q .EQ. 7, 'column numbers of CSRDisplay')
  CLOSE (unit)
  ! Titles of PlotPostScript.
  OPEN (newunit=unit, status='SCRATCH')
  CALL PlotPostScript(1, 1, 0, [1], [1, 2], '', 0, 5.0, 'cm', 0, [0], unit)
  CALL PlotPostScript(1, 1, 0, [1], [1, 2], 'a(b'//CHAR(92), 0, 5.0, 'cm', &
    0, [0], unit)
  REWIND (unit)
  q = 0
  DO
    READ (unit, '(A)', iostat=k) line
    IF (k .NE. 0) EXIT
    IF (INDEX(line, ') Cshow') .GT. 0) THEN
      q = q + 1
      CALL require(line .EQ. '(a'//CHAR(92)//'(b'//CHAR(92)//CHAR(92)// &
        ') Cshow', 'title of PlotPostScript')
    END IF
  END DO
  CALL require(q .EQ. 1, 'empty title of PlotPostScript')
  CLOSE (unit)
END SUBROUTINE test_io_edge_cases

! The report of CSCDisplayInfo. The matrix is in CSC format.
SUBROUTINE test_report()
  INTEGER(I4B), PARAMETER :: big = 100200
  CHARACTER(len=72) :: title
  INTEGER(I4B) :: i, k, pointers(5), rows(8), jw(9), iw(5)
  INTEGER(I4B) :: lower_pointers(5), lower_rows(7)
  INTEGER(I4B), ALLOCATABLE :: ib(:), jb(:), jwb(:), iwb(:)
  REAL(DFP) :: v(8), w(8), guard(40)
  REAL(DFP), ALLOCATABLE :: vb(:), wb(:)
  title = ' Report'
  OPEN (unit=42, status='SCRATCH')
  ! An upper triangular matrix with the diagonals 0, 1 and 3.
  pointers = [1, 2, 4, 6, 9]
  rows = [1, 1, 2, 2, 3, 1, 3, 4]
  v = [1, 5, 2, 6, 3, 1, 7, 4]
  CALL CSCDisplayInfo(4, 42, v, rows, pointers, .TRUE., title, 'KEY     ', &
    'RUA', w, jw, iw)
  CALL require(report_number('Lower bandwidth') .EQ. 0, &
    'report lower bandwidth')
  CALL require(report_number('Upper bandwidth') .EQ. 3, &
    'report upper bandwidth')
  CALL require(report_found('is upper triangular'), 'report upper triangular')
  CALL require(.NOT. report_found('is lower triangular'), 'report not lower')
  CALL require(report_number('strict upper part') .EQ. 4, 'report upper part')
  CALL require(report_number('dominant rows') .EQ. 25, 'report dominant rows')
  CALL require(report_number('dominant columns') .EQ. 25, &
    'report dominant columns')
  CALL require(report_offsets([0, 1, 3]), 'report offsets')
  ! Only the pattern of a lower triangular matrix. The real arrays have one
  ! element, between guard values.
  REWIND (42)
  ENDFILE (42)
  REWIND (42)
  lower_pointers = [1, 3, 5, 7, 8]
  lower_rows = [1, 2, 2, 3, 3, 4, 4]
  guard = [(REAL(i, DFP), i=1, 40)]
  CALL CSCDisplayInfo(4, 42, guard(10:10), lower_rows, lower_pointers, &
    .FALSE., title, 'KEY     ', 'PUA', guard(20:20), jw, iw)
  CALL require(ALL(guard .EQ. [(REAL(i, DFP), i=1, 40)]), &
    'report does not use the dummy arrays')
  CALL require(report_number('Lower bandwidth') .EQ. 1, &
    'report pattern lower')
  CALL require(report_number('Upper bandwidth') .EQ. 0, &
    'report pattern upper')
  CALL require(report_found('is lower triangular'), 'report lower triangular')
  CALL require(.NOT. report_found('is upper triangular'), 'report not upper')
  CALL require(report_number('Matching elements') .EQ. 4, 'report matches')
  CALL require(.NOT. report_found('Frobenius'), 'report without norms')
  CALL require(report_offsets([0, -1]), 'report pattern offsets')
  ! A skew-symmetric matrix: a(2,1) = 3 and a(4,3) = 4.
  REWIND (42)
  ENDFILE (42)
  REWIND (42)
  pointers = [1, 2, 2, 3, 3]
  rows(1:2) = [2, 4]
  v(1:2) = [3, 4]
  CALL CSCDisplayInfo(4, 42, v, rows, pointers, .TRUE., title, 'KEY     ', &
    'RZA', w, jw, iw)
  CALL require(report_number('norm of symmetric') .EQ. 0, &
    'report symmetric part')
  CALL require(ABS(report_number('norm of nonsymmetric') - SQRT(50.0)) &
    .LT. 0.01, &
    'report nonsymmetric part')
  ! Large offsets on both sides of the diagonal.
  REWIND (42)
  ENDFILE (42)
  REWIND (42)
  ALLOCATE (ib(big + 1), jb(big), vb(big), wb(big), jwb(2*big + 1), &
            iwb(big + 1))
  k = 1
  DO i = 1, big
    ib(i) = k
    IF (i .LE. 70) jb(k) = i + 100100
    IF (i .GT. 100100 .AND. i .LE. 100160) jb(k) = i - 100100
    IF (i .LE. 70 .OR. (i .GT. 100100 .AND. i .LE. 100160)) k = k + 1
  END DO
  ib(big + 1) = k
  vb = 1
  CALL CSCDisplayInfo(big, 42, vb, jb, ib, .TRUE., title, 'KEY     ', 'RUA', &
    wb, jwb, iwb)
  CALL require(report_offsets([-100100, 100100]), 'report large offsets')
  CLOSE (42)
END SUBROUTINE test_report

! Find the line with this text.
LOGICAL(LGT) FUNCTION report_found(text, line)
  CHARACTER(*), INTENT(IN) :: text
  CHARACTER(len=200), INTENT(OUT), OPTIONAL :: line
  CHARACTER(len=200) :: one
  INTEGER(I4B) :: stat
  report_found = .FALSE.
  REWIND (42)
  DO
    READ (42, '(A)', iostat=stat) one
    IF (stat .NE. 0) EXIT
    report_found = INDEX(one, text) .GT. 0
    IF (report_found) EXIT
  END DO
  IF (PRESENT(line)) line = one
END FUNCTION report_found

REAL(DFP) FUNCTION report_number(text)
  CHARACTER(*), INTENT(IN) :: text
  CHARACTER(len=200) :: line
  report_number = -HUGE(report_number)
  IF (.NOT. report_found(text, line)) RETURN
  line = line(INDEX(line, '=', BACK=.TRUE.) + 1:)
  READ (line(:INDEX(line, '*') - 1), *) report_number
END FUNCTION report_number

! The line after the title has the offsets between two stars.
LOGICAL(LGT) FUNCTION report_offsets(expected)
  INTEGER(I4B), INTENT(IN) :: expected(:)
  CHARACTER(len=200) :: line
  INTEGER(I4B) :: values(SIZE(expected)), count_read, stat, last
  report_offsets = .FALSE.
  IF (.NOT. report_found('most important', line)) RETURN
  READ (line(INDEX(line, 'The') + 3:), *) count_read
  IF (count_read .NE. SIZE(expected)) RETURN
  READ (42, '(A)') line
  last = INDEX(line, '*', BACK=.TRUE.)
  READ (line(INDEX(line, '*') + 1:last - 1), *, iostat=stat) values
  report_offsets = stat .EQ. 0 .AND. ALL(values .EQ. expected)
END FUNCTION report_offsets

! Partitioners on a 6 x 6 grid graph, and GetPeripheralNode on a path.
SUBROUTINE test_partitioners()
  INTEGER(I4B), PARAMETER :: m = 6, nv = m*m
  INTEGER(I4B) :: jg(5*nv), ig(nv + 1), jp(3*m), ip(m + 1)
  INTEGER(I4B) :: map(4*nv), ptr(4*nv), mask(4*nv), lev(4*nv)
  INTEGER(I4B) :: w1(8*nv), w2(8*nv), riord(4*nv)
  INTEGER(I4B) :: row, col, k, v, ndom, nfirst, init, nlev
  k = 1
  DO row = 1, m
    DO col = 1, m
      v = (row - 1)*m + col
      ig(v) = k
      IF (row .GT. 1) CALL append(jg, k, v - m)
      IF (col .GT. 1) CALL append(jg, k, v - 1)
      CALL append(jg, k, v)
      IF (col .LT. m) CALL append(jg, k, v + 1)
      IF (row .LT. m) CALL append(jg, k, v + m)
    END DO
  END DO
  ig(nv + 1) = k

  nfirst = 1
  riord = 0
  riord(1) = 1
  CALL PartitionByLevelSets(nv, jg, ig, 2, 2, nfirst, riord, ndom, map, ptr, &
    mask, lev, w1)
  CALL partition(nv, ndom, map, ptr, 'PartitionByLevelSets')
  CALL require(ndom .EQ. 4, 'PartitionByLevelSets domain count')

  ndom = 4
  CALL PartitionByDissection(nv, jg, ig, ndom, map, ptr, mask, lev, w1, w2)
  CALL partition(nv, ndom, map, ptr, 'PartitionByDissection')

  map = 0
  CALL PartitionByCenters(nv, jg, ig, ndom, riord, map, ptr, mask, w1, w2)
  CALL partition(nv, ndom, map, ptr, 'PartitionByCenters')

  nfirst = 1
  riord = 0
  riord(1) = 1
  CALL PartitionByCentersTwoWay(nv, jg, ig, 2, 2, nfirst, riord, ndom, map, &
    ptr, mask, w1, w2)
  CALL partition(nv, ndom, map, ptr, 'PartitionByCentersTwoWay')
  CALL require(ndom .EQ. 4, 'PartitionByCentersTwoWay domain count')

  ! The peripheral nodes of a path are its two ends.
  k = 1
  DO v = 1, m
    ip(v) = k
    DO col = MAX(1, v - 1), MIN(m, v + 1)
      jp(k) = col
      k = k + 1
    END DO
  END DO
  ip(m + 1) = k
  mask = 1
  init = 3
  CALL GetPeripheralNode(m, jp, ip, init, mask, 1, nlev, riord, lev)
  CALL require(init .EQ. 1 .OR. init .EQ. m, &
    'GetPeripheralNode finds an end of the path')
  CALL require(nlev .EQ. m, 'GetPeripheralNode level count')

  ! Domains of one node.
  ndom = 4
  map = 0
  CALL PartitionByCenters(m, jp, ip, ndom, riord, map, ptr, mask, w1, w2)
  CALL partition(m, ndom, map, ptr, 'PartitionByCenters on a path')

  ! Disconnected graph: node v is linked only to v + m.
  k = 1
  DO v = 1, 2*m
    ig(v) = k
    CALL append(jg, k, v)
    CALL append(jg, k, MERGE(v + m, v - m, v .LE. m))
  END DO
  ig(2*m + 1) = k
  nfirst = 1
  riord = 0
  riord(1) = 1
  CALL PartitionByLevelSets(2*m, jg, ig, 2, 2, nfirst, riord, ndom, map, &
    ptr, mask, lev, w1)
  CALL partition(2*m, ndom, map, ptr, &
    'PartitionByLevelSets on a disconnected graph')
  CALL require(nfirst .EQ. 1, 'PartitionByLevelSets nfirst')

  ! The first level can have two nodes, and nfirst does not change.
  nfirst = 2
  riord(1:2) = [1, 2]
  CALL PartitionByLevelSets(m, jp, ip, 2, 2, nfirst, riord, ndom, map, ptr, &
    mask, lev, w1)
  CALL partition(m, ndom, map, ptr, &
    'PartitionByLevelSets with two first nodes')
  CALL require(nfirst .EQ. 2, 'PartitionByLevelSets does not change nfirst')
  riord(1:2) = [1, 2]
  CALL PartitionByCentersTwoWay(m, jp, ip, 2, 2, nfirst, riord, ndom, map, &
    ptr, mask, w1, w2)
  CALL partition(m, ndom, map, ptr, &
    'PartitionByCentersTwoWay with two first nodes')
  CALL require(nfirst .EQ. 2, &
    'PartitionByCentersTwoWay does not change nfirst')

  ! From one domain to more domains than nodes. The last ones are empty.
  DO v = 1, m
    ig(v) = v
    jg(v) = v
  END DO
  ig(m + 1) = m + 1
  DO ndom = 1, m + 3
    DO k = 1, 4
      map = -7
      ptr = -7
      w1 = -7
      w2 = -7
      SELECT CASE (k)
      CASE (1)
        CALL PartitionByDissection(m, jp, ip, ndom, map, ptr, mask, lev, w1, &
          w2)
      CASE (2)
        CALL PartitionByDissection(m, jg, ig, ndom, map, ptr, mask, lev, w1, &
          w2)
      CASE (3)
        CALL PartitionByCenters(m, jp, ip, ndom, riord, map, ptr, mask, w1, &
          w2)
      CASE (4)
        CALL PartitionByCenters(m, jg, ig, ndom, riord, map, ptr, mask, w1, &
          w2)
      END SELECT
      IF (k .LE. 2) CALL require(ALL(w1(ndom + 1:) .EQ. -7) .AND. &
        ALL(w2(ndom + 1:) .EQ. -7), 'PartitionByDissection work arrays')
      CALL require(ptr(ndom + 2) .EQ. -7 .AND. map(m + 1) .EQ. -7, &
        'partition array sizes')
      CALL partition(m, MIN(ndom, m), map, ptr, 'any number of domains')
      CALL require(ALL(ptr(MIN(ndom, m) + 1:ndom + 1) .EQ. m + 1), &
        'the last domains are empty')
    END DO
  END DO
END SUBROUTINE test_partitioners

SUBROUTINE append(list, k, node)
  INTEGER(I4B), INTENT(INOUT) :: list(:), k
  INTEGER(I4B), INTENT(IN) :: node
  list(k) = node
  k = k + 1
END SUBROUTINE append

! Every node is in exactly one domain and no domain is empty.
SUBROUTINE partition(nv, ndom, map, ptr, label)
  INTEGER(I4B), INTENT(IN) :: nv, ndom, map(:), ptr(:)
  CHARACTER(*), INTENT(IN) :: label
  INTEGER(I4B) :: i
  CALL require(ptr(1) .EQ. 1 .AND. ptr(ndom + 1) .EQ. nv + 1, &
    label//' covers the graph')
  CALL require(ALL(ptr(2:ndom + 1) .GT. ptr(1:ndom)), &
    label//' domains are non-empty')
  CALL require(ALL([(COUNT(map(1:nv) .EQ. i) .EQ. 1, i=1, nv)]), &
    label//' assigns nodes once')
END SUBROUTINE partition

SUBROUTINE test_postscript()
  INTEGER(I4B) :: unit, ios, points, lines(1)
  LOGICAL(LGT) :: caption
  CHARACTER(120) :: text
  lines = 3
  points = 0
  caption = .FALSE.
  OPEN (newunit=unit, status='scratch', form='formatted')
  CALL PlotPostScript(n, n, 0, ja, ia, 'Test matrix    ', 0, 10.0, 'cm', 1, &
    lines, unit)
  REWIND (unit)
  DO
    READ (unit, '(a)', iostat=ios) text
    IF (ios .NE. 0) EXIT
    IF (text .EQ. '(Test matrix) Cshow') caption = .TRUE.
    IF (LEN_TRIM(text) .EQ. 16 .AND. &
      text(15:16) .EQ. ' p') points = points + 1
  END DO
  CLOSE (unit)
  CALL require(caption, 'PlotPostScript caption is trimmed')
  CALL require(points .EQ. ia(n + 1) - 1, 'PlotPostScript plots each entry')
END SUBROUTINE test_postscript

END PROGRAM main
