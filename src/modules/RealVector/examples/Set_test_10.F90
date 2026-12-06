!> author: Vikas Sharma, Ph. D.
! date: 2026-12-06
! summary: Testing Set from an array or a RealVector_ of another size
! (obj_Set2 and obj_Set26)
!
! Set copies MIN(SIZE(VALUE), SIZE(obj)) entries. It does not allocate
! or resize obj. Extra entries of VALUE are not used. An unallocated
! obj does not change.

PROGRAM main
USE BaseType, ONLY: RealVector_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE RealVector_Method, ONLY: DEALLOCATE
USE RealVector_Method, ONLY: Initiate
USE RealVector_Method, ONLY: Set
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

! Test 1: obj_Set26, VALUE longer than obj
BLOCK
  TYPE(RealVector_) :: a, b
  CALL Initiate(a, 3_I4B)
  CALL Initiate(b, 5_I4B)
  CALL Set(a, 0.0_DFP)
  CALL Set(b, [1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP, 5.0_DFP])
  CALL Set(a, b)
  CALL OK(SIZE(a%val) .EQ. 3 .AND. &
          ALL(ABS(a%val - [1.0_DFP, 2.0_DFP, 3.0_DFP]) .LT. tol), &
          "Set26: VALUE longer than obj")
  CALL DEALLOCATE(a)
  CALL DEALLOCATE(b)
END BLOCK

! Test 2: obj_Set26, VALUE shorter than obj, only leading entries change
BLOCK
  TYPE(RealVector_) :: a, b
  CALL Initiate(a, 4_I4B)
  CALL Initiate(b, 2_I4B)
  CALL Set(a, 9.0_DFP)
  CALL Set(b, [1.0_DFP, 2.0_DFP])
  CALL Set(a, b)
  CALL OK(ALL(ABS(a%val - [1.0_DFP, 2.0_DFP, 9.0_DFP, 9.0_DFP]) &
              .LT. tol), "Set26: VALUE shorter than obj")
  CALL DEALLOCATE(a)
  CALL DEALLOCATE(b)
END BLOCK

! Test 3: obj_Set26, obj not allocated, it stays unallocated
BLOCK
  TYPE(RealVector_) :: a, b
  CALL Initiate(b, 2_I4B)
  CALL Set(b, [1.0_DFP, 2.0_DFP])
  CALL Set(a, b)
  CALL OK(.NOT. ALLOCATED(a%val), "Set26: obj not allocated")
  CALL DEALLOCATE(b)
END BLOCK

! Test 4: obj_Set26, VALUE not allocated, obj does not change
BLOCK
  TYPE(RealVector_) :: a, b
  CALL Initiate(a, 2_I4B)
  CALL Set(a, 7.0_DFP)
  CALL Set(a, b)
  CALL OK(ALL(ABS(a%val - 7.0_DFP) .LT. tol), &
          "Set26: VALUE not allocated")
  CALL DEALLOCATE(a)
END BLOCK

! Test 5: obj_Set2, array longer than obj
BLOCK
  TYPE(RealVector_) :: a
  CALL Initiate(a, 3_I4B)
  CALL Set(a, 0.0_DFP)
  CALL Set(a, [1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP, 5.0_DFP])
  CALL OK(SIZE(a%val) .EQ. 3 .AND. &
          ALL(ABS(a%val - [1.0_DFP, 2.0_DFP, 3.0_DFP]) .LT. tol), &
          "Set2: VALUE longer than obj")
  CALL DEALLOCATE(a)
END BLOCK

! Test 6: obj_Set2, obj not allocated, it stays unallocated
BLOCK
  TYPE(RealVector_) :: a
  CALL Set(a, [1.0_DFP, 2.0_DFP])
  CALL OK(.NOT. ALLOCATED(a%val), "Set2: obj not allocated")
END BLOCK

END PROGRAM main
