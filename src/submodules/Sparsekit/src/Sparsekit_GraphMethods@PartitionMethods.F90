! This program is a part of EASIFEM library
! Copyright (C) 2020-2026  Vikas Sharma, Ph.D
!
! This program is free software: you can redistribute it and/or modify
! it under the terms of the GNU General Public License as published by
! the Free Software Foundation, either version 3 of the License, or
! (at your option) any later version.
!
! This program is distributed in the hope that it will be useful,
! but WITHOUT ANY WARRANTY; without even the implied warranty of
! MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
! GNU General Public License for more details.
!
! You should have received a copy of the GNU General Public License
! along with this program.  If not, see <https://www.gnu.org/licenses/>
!
! This file is part of the modern Fortran version of SPARSKIT 2, which was
! written by Yousef Saad and others.
! Copyright (C) 2005 the Regents of the University of Minnesota
! SPARSKIT is licensed under the GNU Lesser General Public License,
! version 2.1 or any later version (src/modules/Sparsekit/LICENSE.lgpl2.1).
! Changed in December 2026: rewritten in modern Fortran for EASIFEM.

!> author: Y. Saad
! date: 2026-12-20
! summary: Graph partitioning and level sets
!
! The interfaces in `Sparsekit_GraphMethods.F90` document each routine.
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Moved to a submodule of `Sparsekit_GraphMethods`

SUBMODULE(Sparsekit_GraphMethods) PartitionMethods
IMPLICIT NONE

CONTAINS

!----------------------------------------------------------------------------
!                                                        PartitionByLevelSets
!----------------------------------------------------------------------------

MODULE PROCEDURE PartitionByLevelSets
INTEGER(I4B) :: nextdom
INTEGER(I4B) :: j
INTEGER(I4B) :: idom
INTEGER(I4B) :: kdom
INTEGER(I4B) :: jdom
INTEGER(I4B) :: maskval
INTEGER(I4B) :: k
INTEGER(I4B) :: nlev
INTEGER(I4B) :: init
INTEGER(I4B) :: ndp1

maskval = 1
DO j = 1, n
  mask(j) = maskval
END DO
iwk(1) = 0
CALL GetLevelSets(n, ja, ia, nfirst, iwk, mask, maskval, riord, levels, nlev)
CALL CutLevelSets(nlev, riord, levels, ip1, map, mapptr, ndom)
IF (ip2 .EQ. 1) RETURN
ndp1 = ndom + 1
! pack info into array iwk
DO j = 1, ndom + 1
  iwk(j) = ndp1 + mapptr(j)
END DO
DO j = 1, mapptr(ndom + 1) - 1
  iwk(ndp1 + j) = map(j)
END DO
DO idom = 1, ndom
  DO k = mapptr(idom), mapptr(idom + 1) - 1
    mask(map(k)) = idom
  END DO
END DO
nextdom = 1
! jdom = counter for total number of (small) subdomains
jdom = 1
mapptr(jdom) = 1
DO idom = 1, ndom
  maskval = idom
  j = iwk(idom)
  init = iwk(j)
  nextdom = mapptr(jdom)
  ! the full n is needed: subdomain nodes keep their global labels
  CALL GetPeripheralNode(n, ja, ia, init, mask, maskval, nlev, riord, levels)
  CALL CutLevelSets(nlev, riord, levels, ip2, map(nextdom:), mapptr(jdom:), &
    kdom)
  mapptr(jdom) = nextdom
  DO j = jdom, jdom + kdom - 1
    mapptr(j + 1) = nextdom + mapptr(j + 1) - 1
  END DO
  jdom = jdom + kdom
END DO
ndom = jdom - 1
RETURN
END PROCEDURE PartitionByLevelSets

!----------------------------------------------------------------------------
!                                                       PartitionByDissection
!----------------------------------------------------------------------------

MODULE PROCEDURE PartitionByDissection
INTEGER(I4B) :: idom
INTEGER(I4B) :: maskval
INTEGER(I4B) :: k
INTEGER(I4B) :: nlev
INTEGER(I4B) :: init
INTEGER(I4B) :: nextsiz
INTEGER(I4B) :: wantsiz
INTEGER(I4B) :: lev
INTEGER(I4B) :: ko
INTEGER(I4B) :: maxsiz
INTEGER(I4B) :: j
INTEGER(I4B) :: nextdom

idom = 1
nextdom = 0
! domsize(i) = size of domain  i
! iptr(i)  = index of first element of domain i
domsize(idom) = n
iptr(idom) = 1
DO j = 1, n
  mask(j) = 1
END DO
! domain loop
DO WHILE (idom .LT. ndom)
  ! select domain with largest size
  maxsiz = 0
  DO j = 1, idom
    IF (domsize(j) .GT. maxsiz) THEN
      maxsiz = domsize(j)
      nextdom = j
    END IF
  END DO
  ! call GetPeripheralNode on nextdom
  maskval = nextdom
  init = iptr(nextdom)
  CALL GetPeripheralNode(n, ja, ia, init, mask, maskval, nlev, map, levels)
  ! the first level stays in nextdom, whereas its previous initial
  ! point may be moved to the new domain
  iptr(nextdom) = init
  ! determine next subdomain
  nextsiz = 0
  wantsiz = maxsiz/2
  idom = idom + 1
  lev = nlev
  DO WHILE (nextsiz .LT. wantsiz)
    DO k = levels(lev), levels(lev + 1) - 1
      mask(map(k)) = idom
    END DO
    nextsiz = nextsiz + levels(lev + 1) - levels(lev)
    lev = lev - 1
  END DO
  domsize(nextdom) = domsize(nextdom) - nextsiz
  domsize(idom) = nextsiz
  ! new initial point = last point of previous domain
  iptr(idom) = map(levels(nlev + 1) - 1)
END DO
! domains found -- build data structure
mapptr(1) = 1
DO idom = 1, ndom
  mapptr(idom + 1) = mapptr(idom) + domsize(idom)
END DO
DO k = 1, n
  idom = mask(k)
  ko = mapptr(idom)
  map(ko) = k
  mapptr(idom) = ko + 1
END DO
! reset pointers
DO j = ndom, 1, -1
  mapptr(j + 1) = mapptr(j)
END DO
mapptr(1) = 1
RETURN
END PROCEDURE PartitionByDissection

!----------------------------------------------------------------------------
!                                                    PartitionByCentersTwoWay
!----------------------------------------------------------------------------

MODULE PROCEDURE PartitionByCentersTwoWay
INTEGER(I4B) :: i
INTEGER(I4B) :: mid
INTEGER(I4B) :: nsiz
INTEGER(I4B) :: maskval
INTEGER(I4B) :: init
INTEGER(I4B) :: outer
INTEGER(I4B) :: nouter
INTEGER(I4B) :: k

CALL PartitionByLevelSets(n, ja, ia, ip1, ip2, nfirst, riord, ndom, dom, &
  idom, mask, link, jwk)
nouter = 3
DO outer = 1, nouter
  ! set masks
  DO i = 1, ndom
    DO k = idom(i), idom(i + 1) - 1
      mask(dom(k)) = i
    END DO
  END DO
  ! get centers
  DO i = 1, ndom
    nsiz = idom(i + 1) - idom(i)
    init = dom(idom(i))
    maskval = i
    ! use link for local riord -- jwk for other arrays
    CALL GetDomainCenter(n, nsiz, ja, ia, init, mask, maskval, link, jwk, &
      mid, jwk(nsiz + 1:))
    riord(i) = mid
  END DO
  ! do level-set expansion from centers -- save previous diameter
  CALL GrowDomains(n, ja, ia, ndom, riord, jwk, mask, link)
  CALL GetDomainsFromLists(ndom, riord, link, jwk, dom, idom)
END DO
RETURN
END PROCEDURE PartitionByCentersTwoWay

!----------------------------------------------------------------------------
!                                                          PartitionByCenters
!----------------------------------------------------------------------------

MODULE PROCEDURE PartitionByCenters
INTEGER(I4B) :: i
INTEGER(I4B) :: mid
INTEGER(I4B) :: nd
INTEGER(I4B) :: nsiz
INTEGER(I4B) :: maskval
INTEGER(I4B) :: init
INTEGER(I4B) :: outer
INTEGER(I4B) :: nouter
INTEGER(I4B) :: k

! each domain needs a center, so there are at most n domains with nodes
nd = MIN(ndom, n)
nouter = 3
CALL PartitionByDissection(n, ja, ia, nd, dom, idom, mask, link, jwk, &
  jwk(nd + 1:))
! initial points =
DO outer = 1, nouter
  ! set masks
  DO i = 1, nd
    DO k = idom(i), idom(i + 1) - 1
      mask(dom(k)) = i
    END DO
  END DO
  ! get centers
  DO i = 1, nd
    nsiz = idom(i + 1) - idom(i)
    init = dom(idom(i))
    maskval = i
    ! use link for local riord -- jwk for other arrays
    CALL GetDomainCenter(n, nsiz, ja, ia, init, mask, maskval, link, jwk, &
      mid, jwk(nsiz + 1:))
    riord(i) = mid
  END DO
  ! do level-set expansion from centers -- save previous diameter
  CALL GrowDomains(n, ja, ia, nd, riord, jwk, mask, link)
  CALL GetDomainsFromLists(nd, riord, link, jwk, dom, idom)
END DO
! the other domains are empty
idom(nd + 2:ndom + 1) = n + 1
RETURN
END PROCEDURE PartitionByCenters

!----------------------------------------------------------------------------
!                                                                GetLevelSets
!----------------------------------------------------------------------------

MODULE PROCEDURE GetLevelSets
INTEGER(I4B) :: j
INTEGER(I4B) :: ii
INTEGER(I4B) :: nod
INTEGER(I4B) :: istart
INTEGER(I4B) :: iend
LOGICAL(LGT) :: permut

permut = (iperm(1) .NE. 0)
! start pointer structure to levels
nlev = 0
! previous end
istart = 0
ii = 0
! current end
iend = nfirst
! initialize masks to zero -- except nodes of first level
DO j = 1, nfirst
  mask(riord(j)) = 0
END DO
repeat_from_1_3: DO
  repeat_from_1_2: DO
    nlev = nlev + 1
    levels(nlev) = istart + 1
    CALL AddLevelSet(istart, iend, riord, ja, ia, mask, maskval)
    IF (istart .LT. iend) THEN
      CYCLE repeat_from_1_2
    END IF
    EXIT repeat_from_1_2
  END DO repeat_from_1_2
  repeat_from_2_1: DO
    ii = ii + 1
    IF (ii .LE. n) THEN
      nod = ii
      IF (permut) nod = iperm(nod)
      IF (mask(nod) .EQ. maskval) THEN
        ! start a new level
        istart = iend
        iend = iend + 1
        riord(iend) = nod
        mask(nod) = 0
        CYCLE repeat_from_1_3
      ELSE
        CYCLE repeat_from_2_1
      END IF
    END IF
    EXIT repeat_from_2_1
  END DO repeat_from_2_1
  EXIT repeat_from_1_3
END DO repeat_from_1_3
levels(nlev + 1) = iend + 1
DO j = 1, iend
  mask(riord(j)) = maskval
END DO
RETURN
END PROCEDURE GetLevelSets

!----------------------------------------------------------------------------
!                                                                 AddLevelSet
!----------------------------------------------------------------------------

MODULE PROCEDURE AddLevelSet
INTEGER(I4B) :: i
INTEGER(I4B) :: ir
INTEGER(I4B) :: j
INTEGER(I4B) :: k
INTEGER(I4B) :: nod

nod = iend
DO ir = istart + 1, iend
  i = riord(ir)
  DO k = ia(i), ia(i + 1) - 1
    j = ja(k)
    IF (mask(j) .EQ. maskval) THEN
      nod = nod + 1
      mask(j) = 0
      riord(nod) = j
    END IF
  END DO
END DO
istart = iend
iend = nod
RETURN
END PROCEDURE AddLevelSet

!----------------------------------------------------------------------------
!                                                    GetCuthillMcKeeOrdering
!----------------------------------------------------------------------------

MODULE PROCEDURE GetCuthillMcKeeOrdering
INTEGER(I4B) :: ii, jj, k, node, first, ir, istart, iend

DO ii = 1, n
  mask(ii) = 1
  degree(ii) = COUNT(ja(ia(ii):ia(ii + 1) - 1) .NE. ii)
END DO

! riord(1:first) is complete
first = 0
nodeLoop: DO ii = 1, n
  ! one pass is enough for a symmetric pattern
  componentLoop: DO WHILE (mask(ii) .EQ. 1)
    node = GetFirstNode(ii)
    riord(first + 1) = node
    mask(node) = 0
    ir = first
    iend = first + 1

    queueLoop: DO WHILE (ir .LT. iend)
      ir = ir + 1
      node = riord(ir)
      istart = iend
      DO k = ia(node), ia(node + 1) - 1
        jj = ja(k)
        IF (mask(jj) .EQ. 1) THEN
          iend = iend + 1
          riord(iend) = jj
          mask(jj) = 0
        END IF
      END DO
      CALL SortByDegree(riord(istart + 1:iend))
    END DO queueLoop

    first = iend
  END DO componentLoop
END DO nodeLoop

CONTAINS

! Pseudo-peripheral node of the component of start. It uses the free part of
! riord, and it only visits the nodes of this component.
FUNCTION GetFirstNode(start) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: start
  INTEGER(I4B) :: ans

  INTEGER(I4B) :: nlev, nlev0, i1, i2, ilast, j

  ans = start
  nlev0 = 0
  searchLoop: DO
    riord(first + 1) = ans
    mask(ans) = 0
    i1 = first
    i2 = first + 1
    nlev = 0
    levelLoop: DO WHILE (i1 .LT. i2)
      nlev = nlev + 1
      ! the last level is riord(ilast + 1:i2)
      ilast = i1
      CALL AddLevelSet(i1, i2, riord, ja, ia, mask, 1_I4B)
    END DO levelLoop

    DO j = first + 1, i2
      mask(riord(j)) = 1
    END DO

    IF (nlev .LE. nlev0) EXIT searchLoop
    nlev0 = nlev

    ans = riord(ilast + 1)
    DO j = ilast + 2, i2
      IF (degree(riord(j)) .LT. degree(ans)) ans = riord(j)
    END DO
  END DO searchLoop
END FUNCTION GetFirstNode

! Shell sort by degree, and by node number for equal degrees
SUBROUTINE SortByDegree(nodes)
  INTEGER(I4B), INTENT(INOUT) :: nodes(:)

  INTEGER(I4B) :: gap, i, j, key, m

  m = SIZE(nodes)
  gap = 1
  DO WHILE (gap .LT. m / 3)
    gap = 3 * gap + 1
  END DO

  gapLoop: DO WHILE (gap .GE. 1)
    DO i = gap + 1, m
      key = nodes(i)
      j = i
      shiftLoop: DO WHILE (j .GT. gap)
        IF (.NOT. IsBefore(key, nodes(j - gap))) EXIT shiftLoop
        nodes(j) = nodes(j - gap)
        j = j - gap
      END DO shiftLoop
      nodes(j) = key
    END DO
    gap = gap / 3
  END DO gapLoop
END SUBROUTINE SortByDegree

PURE FUNCTION IsBefore(node1, node2) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: node1, node2
  LOGICAL(LGT) :: ans

  ans = degree(node1) .LT. degree(node2) .OR. &
        (degree(node1) .EQ. degree(node2) .AND. node1 .LT. node2)
END FUNCTION IsBefore
END PROCEDURE GetCuthillMcKeeOrdering

!----------------------------------------------------------------------------
!                                                                CutLevelSets
!----------------------------------------------------------------------------

MODULE PROCEDURE CutLevelSets
INTEGER(I4B) :: ib
INTEGER(I4B) :: ktr
INTEGER(I4B) :: ilev
INTEGER(I4B) :: k
INTEGER(I4B) :: nsiz
INTEGER(I4B) :: psiz

ndom = 1
ib = 1
! to add: if (ip .le. 1) then ...
nsiz = levels(nlev + 1) - levels(1)
psiz = (nsiz - ib)/MAX(1, (ip - ndom + 1)) + 1
mapptr(ndom) = ib
ktr = 0
DO ilev = 1, nlev
  ! add all nodes of this level to domain
  DO k = levels(ilev), levels(ilev + 1) - 1
    map(ib) = riord(k)
    ib = ib + 1
    ktr = ktr + 1
    IF (ktr .GE. psiz .OR. k .GE. nsiz) THEN
      ndom = ndom + 1
      mapptr(ndom) = ib
      psiz = (nsiz - ib)/MAX(1, (ip - ndom + 1)) + 1
      ktr = 0
    END IF
  END DO
END DO
ndom = ndom - 1
RETURN
END PROCEDURE CutLevelSets

!----------------------------------------------------------------------------
!                                                                   CutLevels
!----------------------------------------------------------------------------

MODULE PROCEDURE CutLevels
INTEGER(I4B) :: iband
INTEGER(I4B) :: ilev
INTEGER(I4B) :: ktr

ktr = 0
iband = 1
iptr(iband) = 1
DO ilev = 1, nlev
  ktr = ktr + il(ilev + 1) - il(ilev)
  IF (ktr .GT. ip) THEN
    iband = iband + 1
    iptr(iband) = ilev + 1
    ktr = 0
  END IF
END DO
! all levels are in one domain if there are few nodes
IF (iband .EQ. 1 .AND. nlev .GT. 0) iband = 2
iptr(iband) = nlev + 1
ndom = iband - 1
RETURN
END PROCEDURE CutLevels

!----------------------------------------------------------------------------
!                                                             GetMaskedDegree
!----------------------------------------------------------------------------

MODULE PROCEDURE GetMaskedDegree
INTEGER(I4B) :: deg
INTEGER(I4B) :: k

deg = 0
DO k = ia(nod), ia(nod + 1) - 1
  IF (mask(ja(k)) .EQ. maskval) deg = deg + 1
END DO
GetMaskedDegree = deg
RETURN
END PROCEDURE GetMaskedDegree

!----------------------------------------------------------------------------
!                                                           GetPeripheralNode
!----------------------------------------------------------------------------

MODULE PROCEDURE GetPeripheralNode
INTEGER(I4B) :: j
INTEGER(I4B) :: nlevp
INTEGER(I4B) :: deg
INTEGER(I4B) :: nfirst
INTEGER(I4B) :: mindeg
INTEGER(I4B) :: nod
INTEGER(I4B) :: iperm(1)

nlevp = 0
repeat_from_1_1: DO
  CONTINUE
  riord(1) = init
  nfirst = 1
  iperm(1) = 0
  CALL GetLevelSets(n, ja, ia, nfirst, iperm, mask, maskval, riord, levels, &
    nlev)
  IF (nlev .GT. nlevp) THEN
    mindeg = n + 1
    DO j = levels(nlev), levels(nlev + 1) - 1
      nod = riord(j)
      deg = GetMaskedDegree(ja, ia, nod, mask, maskval)
      IF (deg .LT. mindeg) THEN
        init = nod
        mindeg = deg
      END IF
    END DO
    nlevp = nlev
    CYCLE repeat_from_1_1
  END IF
  EXIT repeat_from_1_1
END DO repeat_from_1_1
RETURN
END PROCEDURE GetPeripheralNode

!----------------------------------------------------------------------------
!                                                                 GrowDomains
!----------------------------------------------------------------------------

MODULE PROCEDURE GrowDomains
INTEGER(I4B) :: j
INTEGER(I4B) :: lkend
INTEGER(I4B) :: nod
INTEGER(I4B) :: nodprev
INTEGER(I4B) :: idom
INTEGER(I4B) :: next
INTEGER(I4B) :: i
INTEGER(I4B) :: kk
INTEGER(I4B) :: ii
INTEGER(I4B) :: ilast
INTEGER(I4B) :: nstuck
INTEGER(I4B) :: isiz
INTEGER(I4B) :: nsize
INTEGER(I4B) :: control_state

! initialize nodes and link arrays
! Explicit execution states preserve the resumable control flow.
control_state = 1
control_flow: DO
  SELECT CASE (control_state)
  CASE (1)
    DO j = 1, n
      marker(j) = 0
    END DO
    DO j = 1, ndom
      link(j) = -1
      marker(nodes(j)) = j
      levst(j) = j
      levst(ndom + j) = j
    END DO
    ! ii = next untouched node for restarting new connected component.
    ii = 0
    lkend = ndom
    nod = ndom
    nstuck = 0
    control_state = 2
    CYCLE control_flow
  CASE (2)
    CONTINUE
    idom = GetSmallestDomain(n, ndom, link)
    ! begin level-set loop
    control_state = 3
    CYCLE control_flow
  CASE (3)
    nodprev = nod
    ilast = levst(ndom + idom)
    levst(ndom + idom) = lkend
    next = levst(idom)
    ! linked list traversal loop
    isiz = 0
    nsize = link(idom)
    control_state = 4
    CYCLE control_flow
  CASE (4)
    i = nodes(next)
    isiz = isiz + 1
    ! adjacency list traversal loop
    DO kk = ia(i), ia(i + 1) - 1
      j = ja(kk)
      IF (marker(j) .EQ. 0) THEN
        CALL AddNodeToDomain(j, nod, idom, lkend, levst, link, nodes, marker)
      END IF
    END DO
    ! if last element of the previous level not reached continue
    IF (next .GT. ilast) THEN
      next = link(next)
      IF (next .GT. 0) THEN
        control_state = 4
        CYCLE control_flow
      END IF
    END IF
    ! end level-set traversal
    IF (nodprev .EQ. nod) THEN
      ! link(idom) >0 indicates that set is stuck
      link(idom) = -link(idom)
      nstuck = nstuck + 1
    END IF
    IF (nstuck .LT. ndom) THEN
      control_state = 2
      CYCLE control_flow
    END IF
    ! reset sizes
    DO j = 1, ndom
      IF (link(j) .GT. 0) link(j) = -link(j)
    END DO
    IF (nod .EQ. n) RETURN
    ! stuck. add first non assigned point to smallest domain
    control_state = 5
    CYCLE control_flow
  CASE (5)
    ii = ii + 1
    IF (ii .LE. n) THEN
      IF (marker(ii) .EQ. 0) THEN
        idom = 0
        isiz = n + 1
        DO kk = ia(ii), ia(ii + 1) - 1
          i = marker(ja(kk))
          IF (i .NE. 0) THEN
            nsize = ABS(link(i))
            IF (nsize .LT. isiz) THEN
              isiz = nsize
              idom = i
            END IF
          END IF
        END DO
        ! if no neighboring domain select smallest one
        IF (idom .EQ. 0) idom = GetSmallestDomain(n, ndom, link)
        ! add ii to subdomain idom at end of linked list
        CALL AddNodeToDomain(ii, nod, idom, lkend, levst, link, nodes, marker)
        control_state = 3
        CYCLE control_flow
      ELSE
        control_state = 5
        CYCLE control_flow
      END IF
    END IF
    RETURN
  CASE (6)
    RETURN
  END SELECT
END DO control_flow
END PROCEDURE GrowDomains

!----------------------------------------------------------------------------
!                                                         GetDomainsFromLists
!----------------------------------------------------------------------------

MODULE PROCEDURE GetDomainsFromLists
INTEGER(I4B) :: nod
INTEGER(I4B) :: j
INTEGER(I4B) :: next
INTEGER(I4B) :: ii

nod = 1
iptr(1) = nod
DO j = 1, ndom
  next = levst(j)
  repeat_from_22_1: DO
    ii = nodes(next)
    riord(nod) = ii
    nod = nod + 1
    next = link(next)
    IF (next .GT. 0) THEN
      CYCLE repeat_from_22_1
    END IF
    EXIT repeat_from_22_1
  END DO repeat_from_22_1
  iptr(j + 1) = nod
END DO
RETURN
END PROCEDURE GetDomainsFromLists

!----------------------------------------------------------------------------
!                                                           GetSmallestDomain
!----------------------------------------------------------------------------

MODULE PROCEDURE GetSmallestDomain
INTEGER(I4B) :: i
INTEGER(I4B) :: nsize
INTEGER(I4B) :: isiz

GetSmallestDomain = 0
isiz = n + 1
DO i = 1, ndom
  nsize = -link(i)
  skip_to_10_1: BLOCK
    IF (nsize .LT. 0) THEN
      EXIT skip_to_10_1
    END IF
    IF (nsize .LT. isiz) THEN
      isiz = nsize
      GetSmallestDomain = i
    END IF
  END BLOCK skip_to_10_1
  CONTINUE
END DO
RETURN
END PROCEDURE GetSmallestDomain

!----------------------------------------------------------------------------
!                                                             AddNodeToDomain
!----------------------------------------------------------------------------

MODULE PROCEDURE AddNodeToDomain
INTEGER(I4B) :: ktop

lkend = lkend + 1
nodes(lkend) = new
nod = nod + 1
marker(new) = idom
ktop = levst(idom)
link(lkend) = ktop
link(idom) = link(idom) - 1
levst(idom) = lkend
RETURN
END PROCEDURE AddNodeToDomain

!----------------------------------------------------------------------------
!                                                             GetDomainCenter
!----------------------------------------------------------------------------

MODULE PROCEDURE GetDomainCenter
INTEGER(I4B) :: kfirst
INTEGER(I4B) :: klast
INTEGER(I4B) :: midlev
INTEGER(I4B) :: nlev
INTEGER(I4B) :: newmask
INTEGER(I4B) :: k
INTEGER(I4B) :: kr
INTEGER(I4B) :: kl
INTEGER(I4B) :: init0
INTEGER(I4B) :: nlev0

CALL GetPeripheralNode(n, ja, ia, init, mask, maskval, nlev, riord, levels)
! midlevel = level which cuts domain into 2 roughly equal-size
! regions
midlev = 1
k = 0
repeat_from_1_1: DO
  CONTINUE
  k = k + levels(midlev + 1) - levels(midlev)
  IF (k*2 .LT. nsiz) THEN
    midlev = midlev + 1
    CYCLE repeat_from_1_1
  END IF
  EXIT repeat_from_1_1
END DO repeat_from_1_1
newmask = n + maskval
! assign temporary masks to mid-level elements
! keep the bounds: levels may overlap iwk, which GetPeripheralNode overwrites
kfirst = levels(midlev)
klast = levels(midlev + 1) - 1
DO k = kfirst, klast
  mask(riord(k)) = newmask
END DO
! find pseudo-periph node for mid-level `line'
kr = 1
kl = kr + nsiz
init0 = riord(kfirst)
CALL GetPeripheralNode(n, ja, ia, init0, mask, newmask, nlev0, iwk(kr:), &
  iwk(kl:))
! restore  mask to initial state
DO k = kfirst, klast
  mask(riord(k)) = maskval
END DO
! define center
midlev = 1 + (nlev0 - 1)/2
k = iwk(kl + midlev - 1)
center = iwk(k)
RETURN
END PROCEDURE GetDomainCenter

!----------------------------------------------------------------------------
!                                                          ReversePermutation
!----------------------------------------------------------------------------

MODULE PROCEDURE ReversePermutation
INTEGER(I4B) :: j
INTEGER(I4B) :: k

DO j = 1, n/2
  k = riord(j)
  riord(j) = riord(n - j + 1)
  riord(n - j + 1) = k
END DO
RETURN
END PROCEDURE ReversePermutation

END SUBMODULE PartitionMethods
