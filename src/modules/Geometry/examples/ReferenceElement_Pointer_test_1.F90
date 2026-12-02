!> author: Vikas Sharma, Ph. D.
! date: 2026-11-27
! summary: Pointer to a new reference element with ReferenceElement_Pointer
!
! Description:
!   ReferenceElement_Pointer(xidim, nsd, elemType, ipType) allocates a
!   reference element of the given element type and returns a pointer
!   to it. ReferenceElement_Pointer(refelem) returns a pointer to a new
!   copy of refelem. The caller deallocates the pointer.

PROGRAM main
USE BaseType, ONLY: ReferenceElement_
USE BaseType, ONLY: ReferenceQuadrangle_
USE BaseType, ONLY: ReferenceTriangle_
USE GlobalData, ONLY: Equidistance
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Quadrangle4
USE GlobalData, ONLY: Triangle3
USE GlobalData, ONLY: Triangle6
USE ReferenceElement_Method, ONLY: DEALLOCATE
USE ReferenceElement_Method, ONLY: ReferenceElement_Pointer
USE Test_Method, ONLY: OK
IMPLICIT NONE

CLASS(ReferenceElement_), POINTER :: p, q

! Test 1: linear triangle
p => ReferenceElement_Pointer(xidim=2_I4B, nsd=2_I4B, elemType=Triangle3, &
                              ipType=Equidistance)
CALL OK(ASSOCIATED(p), "Triangle3: associated")
CALL OK(p%name .EQ. Triangle3 .AND. p%order .EQ. 1, "Triangle3: name")
CALL OK(SIZE(p%xij, 2) .EQ. 3, "Triangle3: 3 nodes")
SELECT TYPE (p)
TYPE IS (ReferenceTriangle_)
  CALL OK(.TRUE., "Triangle3: dynamic type")
CLASS DEFAULT
  CALL OK(.FALSE., "Triangle3: dynamic type")
END SELECT

! Test 2: copy of p with the second form
q => ReferenceElement_Pointer(p)
CALL OK(ASSOCIATED(q) .AND. .NOT. ASSOCIATED(q, p), "copy: new target")
CALL OK(q%name .EQ. p%name .AND. SIZE(q%xij, 2) .EQ. 3, "copy: content")
CALL DEALLOCATE (q)
DEALLOCATE (q)
CALL DEALLOCATE (p)
DEALLOCATE (p)

! Test 3: quadratic triangle uses the high order element
p => ReferenceElement_Pointer(xidim=2_I4B, nsd=2_I4B, elemType=Triangle6, &
                              ipType=Equidistance)
CALL OK(p%name .EQ. Triangle6 .AND. p%order .EQ. 2, "Triangle6: name")
CALL OK(SIZE(p%xij, 2) .EQ. 6, "Triangle6: 6 nodes")
CALL OK(p%interpolationPointType .EQ. Equidistance, "Triangle6: ipType")
CALL DEALLOCATE (p)
DEALLOCATE (p)

! Test 4: linear quadrangle
p => ReferenceElement_Pointer(xidim=2_I4B, nsd=2_I4B, &
                              elemType=Quadrangle4, ipType=Equidistance)
SELECT TYPE (p)
TYPE IS (ReferenceQuadrangle_)
  CALL OK(p%name .EQ. Quadrangle4, "Quadrangle4: type and name")
CLASS DEFAULT
  CALL OK(.FALSE., "Quadrangle4: type and name")
END SELECT
CALL DEALLOCATE (p)
DEALLOCATE (p)

END PROGRAM main
