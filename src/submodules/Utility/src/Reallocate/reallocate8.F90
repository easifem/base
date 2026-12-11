

! Each vector is reallocated by the rank-1 Reallocate, so it follows the
! same rule:
! - not allocated: allocate exactly n entries
! - isExpand false or absent: reallocate if the size is not n
! - isExpand true: keep the vector if it has at least n entries,
!   else allocate n * expandFactor entries
! A new allocation is set to zero in full; a kept vector only in its
! first n entries.

CALL Reallocate(vec1, n1, isExpand, expandFactor)
CALL Reallocate(vec2, n2, isExpand, expandFactor)
IF (PRESENT(vec3)) CALL Reallocate(vec3, n3, isExpand, expandFactor)
IF (PRESENT(vec4)) CALL Reallocate(vec4, n4, isExpand, expandFactor)
IF (PRESENT(vec5)) CALL Reallocate(vec5, n5, isExpand, expandFactor)
IF (PRESENT(vec6)) CALL Reallocate(vec6, n6, isExpand, expandFactor)
