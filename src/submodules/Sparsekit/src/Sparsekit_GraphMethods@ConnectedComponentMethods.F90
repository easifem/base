!> author: Laura C. Dutto
! date: 1992-07
! summary: Connected components of a sparse matrix
!
! The interfaces in `Sparsekit_GraphMethods.F90` document each routine.
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Moved to a submodule of `Sparsekit_GraphMethods`

SUBMODULE(Sparsekit_GraphMethods) ConnectedComponentMethods
USE Sparsekit_BlasMethods, ONLY: dcopy
USE Sparsekit_FormatsMethods, ONLY: CSRToCSC
USE Sparsekit_UnaryMethods, ONLY: CSRPermute
IMPLICIT NONE

CONTAINS

!----------------------------------------------------------------------------
!                                               CSRPermuteConnectedComponents
!----------------------------------------------------------------------------

MODULE PROCEDURE CSRPermuteConnectedComponents
INTEGER(I4B) :: iamat
INTEGER(I4B) :: ibloc
INTEGER(I4B) :: iend
INTEGER(I4B) :: iiat
INTEGER(I4B) :: iiend
INTEGER(I4B) :: ijat
INTEGER(I4B) :: ikpw
INTEGER(I4B) :: ilccnx
INTEGER(I4B) :: ilpw
INTEGER(I4B) :: imark
INTEGER(I4B) :: ipos
INTEGER(I4B) :: ireal
INTEGER(I4B) :: long1
INTEGER(I4B) :: long2
INTEGER(I4B) :: mxccex
INTEGER(I4B) :: mxptbl
INTEGER(I4B) :: nbloc0
INTEGER(I4B) :: nfree
INTEGER(I4B) :: ntb
LOGICAL(LGT) :: impr
CHARACTER(len=*), PARAMETER :: chsubr = 'GetBlockComponents'
INTEGER(I4B), ALLOCATABLE :: old_blocks(:)
REAL(DFP), ALLOCATABLE :: matrix_work(:)

ier = 0
impr = iout .GT. 0 .AND. iout .LE. 99
ntb = ia(n + 1) - 1
mxccex = MAX(nblcmx, 20)
! a real number needs the space of two integers
ireal = 2
! size of the largest block
mxptbl = 0
DO ibloc = 1, nbloc
  mxptbl = MAX(mxptbl, nsbloc(ibloc) - nsbloc(ibloc - 1))
END DO
long1 = nbloc*mxptbl
long2 = nbloc*(mxccex + 1)
! Dynamic allocation of memory
iend = 1
iiend = iend
ilpw = iiend
ikpw = ilpw + n
ilccnx = ikpw + long1
imark = ilccnx + long2
iend = imark + n
IF (iend .GT. nw) THEN
  IF (impr) WRITE (iout, 320) nw, iend
  IF (ier .EQ. 0) ier = -1
  RETURN
END IF
nbloc0 = nbloc
old_blocks = nsbloc(0:nbloc0)
! We determine if the matrix has more than NBLOC0 connected components.
CALL GetBlockComponents(n, nbloc, nblcmx, nsbloc, izs(ilpw), izs(ikpw), ia, &
  ja, izs(imark), mxccex, izs(ilccnx), mxptbl, iout, ier)
IF (ier .NE. 0) THEN
  IF (impr) WRITE (iout, 310) chsubr, ier
  nfree = iend - iiend
  CALL ZeroIntVector(izs(iiend), nfree)
  iend = iiend
  RETURN
END IF
IF (nbloc .GT. nbloc0) THEN
  ! The matrix has more than NBLOC0 connected components. So, we
  ! modify the vectors IA and JA to take account of the new permutation.
  nfree = iend - ikpw
  CALL ZeroIntVector(izs(ikpw), nfree)
  iiat = ikpw
  ijat = iiat + n + 1
  iamat = ijat + ntb
  iend = iamat
  IF (job .EQ. 1) iend = iamat + ireal*ntb
  IF (iend .GT. nw) THEN
    IF (impr) WRITE (iout, 320) nw, iend
    IF (ier .EQ. 0) ier = -1
    ! the matrix did not change, so the blocks must not change
    nbloc = nbloc0
    nsbloc(0:nbloc0) = old_blocks
    ! do not write outside of izs
    nfree = nw + 1 - iiend
    CALL ZeroIntVector(izs(iiend), nfree)
    iend = iiend
    RETURN
  END IF
  ! We copy IA and JA on IAT and JAT respectively
  CALL CopyIntVector(n + 1, ia, izs(iiat))
  CALL CopyIntVector(ntb, ja, izs(ijat))
  ALLOCATE (matrix_work(ntb))
  IF (job .EQ. 1) CALL dcopy(ntb, amat, 1, matrix_work, 1)
  CALL CSRPermute(n, matrix_work, izs(ijat), izs(iiat), amat, ja, ia, &
    izs(ilpw), izs(ilpw), job)
  ipos = 1
  ! We sort columns inside JA.
  CALL CSRToCSC(n, job, ipos, amat, ja, ia, matrix_work, izs(ijat), izs(iiat))
END IF
! We modify the ordering of unknowns in LPW
CALL ComposePermutation(n, lpw, izs(ilpw))
nfree = iend - iiend
CALL ZeroIntVector(izs(iiend), nfree)
iend = iiend
RETURN
310 FORMAT(' ***CSRPermuteConnectedComponents*** ERROR IN ', a, '. IER = ', &
  i8)
320 FORMAT(' ***CSRPermuteConnectedComponents*** THERE IS NOT', &
  ' ENOUGH MEMORY IN THE WORK', ' VECTOR.'/13x, ' ALLOWED MEMORY = ', i10, &
    '  - NEEDED', ' MEMORY = ', i10)
RETURN
END PROCEDURE CSRPermuteConnectedComponents

!----------------------------------------------------------------------------
!                                                   CSRGetConnectedComponents
!----------------------------------------------------------------------------

MODULE PROCEDURE CSRGetConnectedComponents
INTEGER(I4B) :: i
INTEGER(I4B) :: icomp
INTEGER(I4B) :: idiag
INTEGER(I4B) :: indx
INTEGER(I4B) :: ipos
INTEGER(I4B) :: ir
INTEGER(I4B) :: iroot
INTEGER(I4B) :: jroot
INTEGER(I4B) :: nccnex
INTEGER(I4B) :: nodes
LOGICAL(LGT) :: impr

ier = 0
ipos = ia(1) - 1
impr = iout .GT. 0 .AND. iout .LE. 99
! Each component is a tree in mark. The root is its smallest node.
CALL SetIdentityPermutation(n, mark)
DO i = 1, n
  DO ir = ia(i) - ipos, ia(i + 1) - ipos - 1
    iroot = root(i)
    jroot = root(ja(ir) - icol0)
    mark(MAX(iroot, jroot)) = MIN(iroot, jroot)
  END DO
END DO
DO i = 1, n
  mark(i) = mark(mark(i))
END DO
! Number the components. Here kpw has the number of each root.
CALL ZeroIntVector(kpw, n)
nccnex = 0
DO i = 1, n
  IF (only_diagonal(i) .OR. kpw(mark(i)) .NE. 0) CYCLE
  nccnex = nccnex + 1
  kpw(mark(i)) = nccnex
END DO
! The other nodes have only a diagonal element. They form the last component.
idiag = 0
DO i = 1, n
  IF (kpw(mark(i)) .NE. 0) CYCLE
  IF (idiag .EQ. 0) THEN
    nccnex = nccnex + 1
    idiag = nccnex
  END IF
  kpw(mark(i)) = idiag
END DO
IF (nccnex .GT. mxccnx) THEN
  IF (impr) WRITE (iout, 320) nccnex, mxccnx
  ier = -1
  RETURN
END IF
IF (idiag .GT. 0 .AND. impr) WRITE (iout, 340)
! count the nodes of each component
CALL ZeroIntVector(lccnex(1), nccnex)
DO i = 1, n
  mark(i) = kpw(mark(i))
  lccnex(mark(i)) = lccnex(mark(i)) + 1
END DO
indx = 0
DO icomp = 1, nccnex
  nodes = lccnex(icomp)
  lccnex(icomp) = indx
  indx = indx + nodes
END DO
! sort the nodes by components
DO i = 1, n
  icomp = mark(i)
  lccnex(icomp) = lccnex(icomp) + 1
  kpw(lccnex(icomp)) = i
END DO
mxccnx = nccnex
lccnex(0) = nccnex
RETURN
320 FORMAT(' ***CSRGetConnectedComponents*** THE ALLOWED NUMBER', &
  ' OF CONNECTED COMPONENTS', ' IS NOT ENOUGH.'/13x, ' NECESSARY NUMBER = ', &
  i0, 5x, ' ALLOWED NUMBER = ', i0)
340 FORMAT(/' ***CSRGetConnectedComponents*** THE LAST CONNECTED', &
  ' COMPONENT WILL', ' HAVE THE DIAGONAL VERTICES.')

CONTAINS

! root of the tree with this node. It also makes the path shorter.
INTEGER(I4B) FUNCTION root(node)
  INTEGER(I4B), INTENT(IN) :: node
  root = node
  DO WHILE (mark(root) .NE. root)
    mark(root) = mark(mark(root))
    root = mark(root)
  END DO
END FUNCTION root

LOGICAL(LGT) FUNCTION only_diagonal(node)
  INTEGER(I4B), INTENT(IN) :: node
  only_diagonal = ia(node + 1) - ia(node) .EQ. 1
  IF (only_diagonal) only_diagonal = ja(ia(node) - ipos) - icol0 .EQ. node
END FUNCTION only_diagonal
END PROCEDURE CSRGetConnectedComponents

!----------------------------------------------------------------------------
!                                                            RelabelComponent
!----------------------------------------------------------------------------

MODULE PROCEDURE RelabelComponent
INTEGER(I4B) :: i

ncount = 0
DO i = 1, n
  IF (mark(i) .EQ. mccnex) THEN
    mark(i) = iccnex
    ncount = ncount + 1
  END IF
END DO
RETURN
END PROCEDURE RelabelComponent

!----------------------------------------------------------------------------
!                                                             AppendComponent
!----------------------------------------------------------------------------

MODULE PROCEDURE AppendComponent
INTEGER(I4B) :: i

DO i = 1, n
  IF (mark(i) .EQ. mccnex) THEN
    mark(i) = iccnex
    indx = indx + 1
    kpw(indx) = i
  END IF
END DO
RETURN
END PROCEDURE AppendComponent

!----------------------------------------------------------------------------
!                                                          GetBlockComponents
!----------------------------------------------------------------------------

MODULE PROCEDURE GetBlockComponents
INTEGER(I4B) :: ibloc
INTEGER(I4B) :: icc
INTEGER(I4B) :: ik0
INTEGER(I4B) :: ik1
INTEGER(I4B) :: ilccnx
INTEGER(I4B) :: info
INTEGER(I4B) :: ins0
INTEGER(I4B) :: isor
INTEGER(I4B) :: kpibl
INTEGER(I4B) :: lcc0
INTEGER(I4B) :: nccnex
INTEGER(I4B) :: newblc
INTEGER(I4B) :: nsb
INTEGER(I4B) :: nsfin
INTEGER(I4B) :: ntb0
LOGICAL(LGT) :: impr
CHARACTER(len=*), PARAMETER :: chsubr = 'CSRGetConnectedComponents'

ier = 0
nsb = 0
impr = iout .GT. 0 .AND. iout .LE. 99
isor = 0
newblc = 0
DO ibloc = 1, nbloc
  ik0 = nsbloc(ibloc - 1)
  ik1 = nsbloc(ibloc)
  ntb0 = ia(ik0 + 1)
  skip_to_100_2: BLOCK
    ntb0 = ntb0 - 1
    ins0 = ik1 - ik0
    IF (ins0 .LE. 0) THEN
      ier = -1
      EXIT skip_to_100_2
    END IF
    ! We need more memory place for KPW1 because of parallel computation
    kpibl = (ibloc - 1)*mxptbl
    CALL SetIdentityPermutation(ins0, kpw(kpibl + 1))
    nccnex = mxccex
    ilccnx = (mxccex + 1)*(ibloc - 1) + 1
    ! Call to the main routine: CSRGetConnectedComponents
    CALL CSRGetConnectedComponents(ins0, ik0, nccnex, lccnex(ilccnx), &
      kpw(kpibl + 1), ia(ik0 + 1), ja(ntb0 + 1), mark(ik0 + 1), isor, info)
    ier = ier + info
    skip_to_100_1: BLOCK
      IF (info .NE. 0 .OR. nccnex .LT. 1) THEN
        EXIT skip_to_100_1
      END IF
      ! We add the new connected components on NEWBLC
      newblc = newblc + nccnex
      ! We define LPW different from the identity only if there are more
      ! than one connected component in this block
      IF (nccnex .EQ. 1) THEN
        CALL SetIdentityPermutation(ins0, lpw(ik0 + 1))
      ELSE
        CALL InvertPermutation(ins0, kpw(kpibl + 1), lpw(ik0 + 1))
      END IF
      CALL ScaleShiftIntVector(ins0, ik0, 1, lpw(ik0 + 1))
    END BLOCK skip_to_100_1
  END BLOCK skip_to_100_2
  CONTINUE
END DO
IF (ier .NE. 0) THEN
  IF (impr) WRITE (iout, 318) chsubr, ier
  RETURN
END IF
IF (newblc .EQ. nbloc) THEN
  RETURN
END IF
IF (newblc .GT. nblcmx) THEN
  IF (impr) WRITE (iout, 330) newblc, nblcmx
  IF (ier .EQ. 0) ier = -1
  RETURN
END IF
! We modify the number of blocks to indicate the number of connected
! components in the matrix.
newblc = 0
nsfin = 0
DO ibloc = 1, nbloc
  ilccnx = (mxccex + 1)*(ibloc - 1) + 1
  nccnex = lccnex(ilccnx)
  IF (nccnex .GT. 1 .AND. impr) WRITE (iout, 420) ibloc, nccnex
  lcc0 = 0
  DO icc = 1, nccnex
    newblc = newblc + 1
    nsb = lccnex(ilccnx + icc)
    ! Be careful! In LCCNEX we have the cumulated number of vertices
    nsbloc(newblc) = nsfin + nsb
    IF (nccnex .GT. 1 .AND. impr) WRITE (iout, 425) icc, nsb - lcc0
    lcc0 = nsb
  END DO
  nsfin = nsfin + nsb
END DO
nbloc = newblc
RETURN
318 FORMAT(' ***GetBlockComponents*** ERROR IN ', a, '. IER = ', i8)
330 FORMAT(' ***GetBlockComponents*** THE MEMORY SPACE', &
  ' ALLOWED FOR NSBLOC IS', ' NOT ENOUGH.'/13x, &
  ' NUMBER (NECESSARY) OF CONNECTED', ' COMPONENTS = ', i0/13x, &
    ' MAXIMAL NUMBER OF BLOCKS', 14x, '= ', i0)
420 FORMAT(' *** The block ', i0, ' has ', i0, ' connected', &
  ' components. The number of vertices by component is:')
425 FORMAT(5x, 'Component No.', i0, ' - Number of vertices = ', i0)
RETURN
END PROCEDURE GetBlockComponents

!----------------------------------------------------------------------------
!                                                               CopyIntVector
!----------------------------------------------------------------------------

MODULE PROCEDURE CopyIntVector
INTEGER(I4B) :: i

! We copy the vector IX on the vector IY
IF (n .LE. 0) RETURN
DO i = 1, n
  iy(i) = ix(i)
END DO
RETURN
END PROCEDURE CopyIntVector

!----------------------------------------------------------------------------
!                                                          ComposePermutation
!----------------------------------------------------------------------------

MODULE PROCEDURE ComposePermutation
INTEGER(I4B) :: i0

DO i0 = 1, n
  lpw0(i0) = lpw1(lpw0(i0))
END DO
RETURN
END PROCEDURE ComposePermutation

!----------------------------------------------------------------------------
!                                                           InvertPermutation
!----------------------------------------------------------------------------

MODULE PROCEDURE InvertPermutation
INTEGER(I4B) :: i0
INTEGER(I4B) :: i1

! KPW is the inverse of LPW
DO i0 = 1, n
  i1 = lpw(i0)
  kpw(i1) = i0
END DO
RETURN
END PROCEDURE InvertPermutation

!----------------------------------------------------------------------------
!                                                      SetIdentityPermutation
!----------------------------------------------------------------------------

MODULE PROCEDURE SetIdentityPermutation
INTEGER(I4B) :: i

! The vector LPW is initialized as the identity.
DO i = 1, n
  lpw(i) = i
END DO
RETURN
END PROCEDURE SetIdentityPermutation

!----------------------------------------------------------------------------
!                                                               ZeroIntVector
!----------------------------------------------------------------------------

MODULE PROCEDURE ZeroIntVector
INTEGER(I4B) :: i

! We initialize to ZERO an integer vector of length NMOT.
IF (nmot .LE. 0) RETURN
DO i = 1, nmot
  m(i) = 0
END DO
RETURN
END PROCEDURE ZeroIntVector

!----------------------------------------------------------------------------
!                                                         ScaleShiftIntVector
!----------------------------------------------------------------------------

MODULE PROCEDURE ScaleShiftIntVector
INTEGER(I4B) :: i
INTEGER(I4B) :: nmax

! We add NALPHA to each element of NBETA * IA:
! ia(i) = nalpha + nbeta * ia(i)
IF (n .LE. 0) RETURN
nmax = 500
IF (nalpha .EQ. 0) THEN
  IF (nbeta .EQ. 1) RETURN
  IF (nbeta .EQ. -1) THEN
    DO i = 1, n
      ia(i) = -ia(i)
    END DO
  ELSE
    DO i = 1, n
      ia(i) = nbeta*ia(i)
    END DO
  END IF
  RETURN
END IF
IF (nbeta .EQ. 0) THEN
  DO i = 1, n
    ia(i) = nalpha
  END DO
  RETURN
END IF
IF (nbeta .EQ. -1) THEN
  DO i = 1, n
    ia(i) = nalpha - ia(i)
  END DO
ELSE IF (nbeta .EQ. 1) THEN
  DO i = 1, n
    ia(i) = nalpha + ia(i)
  END DO
ELSE
  DO i = 1, n
    ia(i) = nalpha + nbeta*ia(i)
  END DO
END IF
RETURN
END PROCEDURE ScaleShiftIntVector

END SUBMODULE ConnectedComponentMethods
