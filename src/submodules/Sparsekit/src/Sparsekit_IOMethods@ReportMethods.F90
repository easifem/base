!> author: Y. Saad
! date: 2026-12-20
! summary: Statistics report about a sparse matrix
!
! The interfaces in `Sparsekit_IOMethods.F90` document each routine.
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Moved to a submodule of `Sparsekit_IOMethods`

SUBMODULE(Sparsekit_IOMethods) ReportMethods
USE Sparsekit_FormatsMethods, ONLY: CSRToCSC
USE Sparsekit_StatisticsMethods, ONLY: CSRGetSymmetry
USE Sparsekit_StatisticsMethods, ONLY: CSCGetAverageColumnLength
USE Sparsekit_StatisticsMethods, ONLY: CSRGetBandPart
USE Sparsekit_StatisticsMethods, ONLY: CSRGetBandwidth
USE Sparsekit_StatisticsMethods, ONLY: CSCGetDiagonalDominance
USE Sparsekit_StatisticsMethods, ONLY: CSRGetDiagonalDistance
USE Sparsekit_StatisticsMethods, ONLY: CSRGetFrobeniusNorm
USE Sparsekit_StatisticsMethods, ONLY: GetImportantDiagonals
USE Sparsekit_StatisticsMethods, ONLY: CSCGetRowColumnLengths
USE Sparsekit_StatisticsMethods, ONLY: CSCGetTriangleCounts
USE Sparsekit_StatisticsMethods, ONLY: CSCGetSkylineSize
USE Sparsekit_UnaryMethods, ONLY: CSRGetBlockSize
IMPLICIT NONE

CONTAINS

!----------------------------------------------------------------------------
!                                                              CSCDisplayInfo
!----------------------------------------------------------------------------

MODULE PROCEDURE CSCDisplayInfo
REAL(DFP) :: av
REAL(DFP) :: bndav
REAL(DFP) :: ddomc
REAL(DFP) :: ddomr
REAL(DFP) :: dist
REAL(DFP) :: fan
REAL(DFP) :: fas
REAL(DFP) :: fnorm
INTEGER(I4B) :: i
INTEGER(I4B) :: iband
INTEGER(I4B) :: imatch
INTEGER(I4B) :: ipar1
INTEGER(I4B) :: ipos
INTEGER(I4B) :: j
INTEGER(I4B) :: jb1
INTEGER(I4B) :: jb2
INTEGER(I4B) :: job
INTEGER(I4B) :: k
INTEGER(I4B) :: k1
INTEGER(I4B) :: k2
INTEGER(I4B) :: ml
INTEGER(I4B) :: mu
INTEGER(I4B) :: n2
INTEGER(I4B) :: nblk
INTEGER(I4B) :: ndiag
INTEGER(I4B) :: nlower
INTEGER(I4B) :: nnz
INTEGER(I4B) :: nsky
INTEGER(I4B) :: nupper
INTEGER(I4B) :: nzcol
INTEGER(I4B) :: nzmaxc
INTEGER(I4B) :: nzmaxr
INTEGER(I4B) :: nzminc
INTEGER(I4B) :: nzminr
INTEGER(I4B) :: nzrow
REAL(DFP) :: st
REAL(DFP) :: std
INTEGER(I4B) :: nzdiag
REAL(DFP) :: amx
CHARACTER(len=61) :: tmpst
CHARACTER(len=120) :: wide
LOGICAL(LGT) :: skew
LOGICAL(LGT) :: sym
REAL(DFP), ALLOCATABLE :: zeros(:)
REAL(DFP), ALLOCATABLE :: zeros_t(:)
REAL(DFP) :: dcount(20)
INTEGER(I4B) :: ioff(20)

DATA ipar1/1/
WRITE (iout, 99)
WRITE (iout, 97) title(2:72), key, TYPE
97 FORMAT(2x, ' * ', a71, ' *'/, 2x, ' *', 20x, 'Key = ', a8, ' , Type = ', &
  a3, 25x, ' *')
IF (.NOT. valued) WRITE (iout, 98)
98 FORMAT(2x, ' * No values provided - Information on pattern only', 23x, &
  ' *')
nnz = ia(n + 1) - ia(1)
skew = TYPE(2:2) .EQ. 'Z' .OR. TYPE(2:2) .EQ. 'z'
sym = TYPE(2:2) .EQ. 'S' .OR. TYPE(2:2) .EQ. 's' .OR. skew
WRITE (iout, 99)
WRITE (iout, 100) n, nnz
job = 0
IF (valued) job = 1
ipos = 1
CALL CSRToCSC(n, job, ipos, a, ja, ia, ao, jao, iao)
CALL CSRToCSC(n, job, ipos, ao, jao, iao, a, ja, ia)
! computing max bandwith, max number of nonzero elements per column
! min nonzero elements per column/row, row/column diagonal dominance
! occurences, average distance of an element from diagonal, number of
! elemnts in lower and upper parts, ...
! jao will be modified later, so we call CSCGetSkylineSize here
CALL CSCGetSkylineSize(n, sym, ja, ia, jao, iao, nsky)
CALL CSCGetTriangleCounts(n, ja, ia, nlower, nupper, ndiag)
CALL CSCGetAverageColumnLength(n, ia, av, st)
! write out info
IF (sym) nupper = nlower
WRITE (iout, 101) av, st
IF (nupper .EQ. 0) WRITE (iout, 105)
IF (nlower .EQ. 0) WRITE (iout, 106)
WRITE (iout, 107) nlower
WRITE (iout, 108) nupper
WRITE (iout, 109) ndiag
CALL CSCGetRowColumnLengths(n, sym, ja, ia, iao, nzmaxc, nzminc, nzmaxr, &
  nzminr, nzcol, nzrow)
WRITE (iout, 1020) nzmaxc, nzminc
IF (.NOT. sym) WRITE (iout, 1021) nzmaxr, nzminr
IF (nzcol .NE. 0) WRITE (iout, 116) nzcol
IF (nzrow .NE. 0) WRITE (iout, 115) nzrow
CALL CSCGetDiagonalDominance(n, sym, valued, a, ja, ia, ao, jao, iao, ddomc, &
  ddomr)
! symmetry and near symmetry - Frobenius  norms
CALL CSRGetDiagonalDistance(n, nnz, ja, ia, dist, std)
IF (valued) THEN
  CALL CSRGetFrobeniusNorm(n, sym, a, ja, ia, fnorm)
  CALL CSRGetSymmetry(n, sym, a, ja, ia, ao, jao, iao, imatch, av, fas, fan)
  IF (skew) THEN
    ! CSRGetSymmetry assumes a symmetric matrix
    fan = fas
    fas = 0.0_DFP
  END IF
  amx = 0.0_DFP
  DO k = 1, nnz
    amx = MAX(amx, ABS(a(k)))
  END DO
ELSE
  ! a and ao can be dummy arrays, and only the pattern is important here
  ALLOCATE (zeros(nnz), zeros_t(nnz))
  zeros = 0.0_DFP
  CALL CSRGetSymmetry(n, sym, zeros, ja, ia, zeros_t, jao, iao, imatch, av, &
    fas, fan)
END IF
WRITE (iout, 103) imatch, av, dist, std
WRITE (iout, 96)
IF (valued) THEN
  WRITE (iout, 104) fnorm, fas, fan, amx, 100*ddomr, &
    100*ddomc
  WRITE (iout, 96)
END IF
! bandedness- main diagonals ----------------------- -
n2 = n + n - 1
DO i = 1, n2
  jao(i) = 0
END DO
DO i = 1, n
  k1 = ia(i)
  k2 = ia(i + 1) - 1
  DO k = k1, k2
    j = ja(k)
    jao(n + i - j) = jao(n + i - j) + 1
  END DO
END DO
! the matrix is in CSC format, so the lower and upper parts change places
CALL CSRGetBandwidth(n, ja, ia, mu, ml, iband, bndav)
! write bandwidth information .
WRITE (iout, 117) ml, mu, iband, bndav
WRITE (iout, 1175) nsky
CALL CSRGetBandPart(n, ia, jao, 90, jb2)
CALL CSRGetBandPart(n, ia, jao, 80, jb1)
WRITE (iout, 112) 2*jb2 + 1, 2*jb1 + 1
nzdiag = 0
n2 = n + n - 1
DO i = 1, n2
  IF (jao(i) .NE. 0) nzdiag = nzdiag + 1
END DO
CALL GetImportantDiagonals(n, nnz, jao, ipar1, ndiag, ioff, dcount)
WRITE (iout, 118) nzdiag
IF (ANY(ioff(1:ndiag) .LT. -9999 .OR. ioff(1:ndiag) .GT. 99999)) THEN
  ! large offsets need more space
  WRITE (wide, '(10i12)') ioff(1:ndiag)
  WRITE (iout, 1105) ndiag, wide(1:MAX(61, 12*ndiag))
ELSE
  WRITE (tmpst, '(10i6)') (ioff(j), j=1, ndiag)
  WRITE (iout, 110) ndiag, tmpst
END IF
WRITE (tmpst, '(10f6.1)') (dcount(j), j=1, ndiag)
WRITE (iout, 111) tmpst
WRITE (iout, 96)
! determine block size if matrix is a block matrix..
CALL CSRGetBlockSize(n, ja, ia, nblk)
IF (nblk .LE. 1) THEN
  WRITE (iout, 113)
ELSE
  WRITE (iout, 114) nblk
END IF
WRITE (iout, 96)
! done. Next define all the formats
99 FORMAT(2x, 38(' *'))
96 FORMAT(6x, ' *', 65('-'), '*')
100 FORMAT(6x, ' *  Dimension N                                      = ', &
  i10, '  *'/6x, ' *  Number of nonzero elements                       = ', &
  i10, '  *')
101 FORMAT(6x, ' *  Average number of nonzero elements/Column        = ', &
  f10.4, '  *'/6x, &
  ' *  Standard deviation for above average             = ', f10.4, '  *')
1020 FORMAT(6x, ' *  Weight of longest column                         = ', &
  i10, '  *'/6x, ' *  Weight of shortest column                        = ', &
  i10, '  *')
1021 FORMAT(6x, ' *  Weight of longest row                            = ', &
  i10, '  *'/6x, ' *  Weight of shortest row                           = ', &
  i10, '  *')
117 FORMAT(6x, ' *  Lower bandwidth  (max: i-j, a(i,j) .ne. 0)       = ', &
  i10, '  *'/6x, ' *  Upper bandwidth  (max: j-i, a(i,j) .ne. 0)       = ', &
  i10, '  *'/6x, ' *  Maximum Bandwidth                                = ', &
  i10, '  *'/6x, ' *  Average Bandwidth                                = ', &
  e10.3, '  *')
1175 FORMAT(6x, ' *  Number of nonzeros in skyline storage            = ', &
  i10, '  *')
103 FORMAT(6x, ' *  Matching elements in symmetry                    = ', &
  i10, '  *'/6x, ' *  Relative Symmetry Match (symmetry=1)             = ', &
  f10.4, '  *'/6x, &
  ' *  Average distance of a(i,j)  from diag.           = ', e10.3, &
  '  *'/6x, ' *  Standard deviation for above average             = ', &
  e10.3, '  *')
104 FORMAT(6x, ' *  Frobenius norm of A                              = ', &
  e10.3, '  *'/6x, &
  ' *  Frobenius norm of symmetric part                 = ', e10.3, &
  '  *'/6x, ' *  Frobenius norm of nonsymmetric part              = ', &
  e10.3, '  *'/6x, &
  ' *  Maximum element in A                             = ', e10.3, &
  '  *'/6x, ' *  Percentage of weakly diagonally dominant rows    = ', &
  e10.3, '  *'/6x, &
  ' *  Percentage of weakly diagonally dominant columns = ', e10.3, '  *')
105 FORMAT(6x, ' *  The matrix is lower triangular ...       ', 21x, ' *')
106 FORMAT(6x, ' *  The matrix is upper triangular ...       ', 21x, ' *')
107 FORMAT(6x, ' *  Nonzero elements in strict lower part            = ', &
  i10, '  *')
108 FORMAT(6x, ' *  Nonzero elements in strict upper part            = ', &
  i10, '  *')
109 FORMAT(6x, ' *  Nonzero elements in main diagonal                = ', &
  i10, '  *')
110 FORMAT(6x, ' *  The ', i2, ' most important', &
  ' diagonals are (offsets)    : ', 10x, '  *', /, 6x, ' *', a61, 3x, ' *')
1105 FORMAT(6x, ' *  The ', i2, ' most important', &
  ' diagonals are (offsets)    : ', 10x, '  *', /, 6x, ' *', a, 3x, ' *')
111 FORMAT(6x, ' *  The accumulated percentages they represent are ', &
  '  : ', 10x, '  *', /, 6x, ' *', a61, 3x, ' *')
112 FORMAT(6x, ' *  90% of matrix is in the band of width            = ', &
  i10, '  *', /, 6x, &
  ' *  80% of matrix is in the band of width            = ', i10, '  *')
113 FORMAT(6x, ' *  The matrix does not have a block structure ', 19x, ' *')
114 FORMAT(6x, ' *  Block structure found with block size            = ', &
  i10, '  *')
115 FORMAT(6x, ' *  There are zero rows. Number of such rows         = ', &
  i10, '  *')
116 FORMAT(6x, ' *  There are zero columns. Number of such columns   = ', &
  i10, '  *')
118 FORMAT(6x, ' *  The total number of nonvoid diagonals is         = ', &
  i10, '  *')
RETURN
END PROCEDURE CSCDisplayInfo

END SUBMODULE ReportMethods
