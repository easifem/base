!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: Copies of points and plain elements with ReferenceElement_Pointer
!
! Description:
!   ReferenceElement_Pointer(refelem) also copies a point. If refelem is
!   a plain ReferenceElement_, its name gives the type of the copy. If
!   the name is not an element type, the result is a null pointer. Debug
!   builds print an error message for that case.

PROGRAM main
USE BaseType, ONLY: ReferenceElement_
USE BaseType, ONLY: ReferencePoint_
USE BaseType, ONLY: ReferenceTriangle_
USE GlobalData, ONLY: Equidistance
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Point1
USE GlobalData, ONLY: Triangle6
USE ReferenceElement_Method, ONLY: DEALLOCATE
USE ReferenceElement_Method, ONLY: Initiate
USE ReferenceElement_Method, ONLY: ReferenceElement_Pointer
USE Test_Method, ONLY: OK
IMPLICIT NONE

CLASS(ReferenceElement_), POINTER :: p, q
TYPE(ReferenceElement_) :: base
LOGICAL :: isok

! Test 1: copy of a point
p => ReferenceElement_Pointer(xidim=0_I4B, nsd=3_I4B, elemType=Point1, &
                              ipType=Equidistance)
q => ReferenceElement_Pointer(p)
isok = .FALSE.
SELECT TYPE (q)
TYPE IS (ReferencePoint_)
  isok = q%name .EQ. Point1
END SELECT
CALL OK(isok, "Point1: copy")
CALL DEALLOCATE (q)
DEALLOCATE (q)
CALL DEALLOCATE (p)
DEALLOCATE (p)

! Test 2: copy of a ReferenceElement_ that holds a Triangle6
p => ReferenceElement_Pointer(xidim=2_I4B, nsd=2_I4B, elemType=Triangle6, &
                              ipType=Equidistance)
CALL Initiate(base, p)
q => ReferenceElement_Pointer(base)
isok = .FALSE.
SELECT TYPE (q)
TYPE IS (ReferenceTriangle_)
  isok = q%name .EQ. Triangle6 .AND. SIZE(q%xij, 2) .EQ. 6
END SELECT
CALL OK(isok, "ReferenceElement_ with Triangle6: copy")
CALL DEALLOCATE (q)
DEALLOCATE (q)
CALL DEALLOCATE (p)
DEALLOCATE (p)

! Test 3: copy of a ReferenceElement_ without a name
CALL DEALLOCATE (base)
q => ReferenceElement_Pointer(base)
CALL OK(.NOT. ASSOCIATED(q), "ReferenceElement_ without a name: null")

END PROGRAM main
