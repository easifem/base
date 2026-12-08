!> author: Vikas Sharma, Ph. D.
! date: 2026-12-06
! summary: Testing that Add of a strided range stops at iend
!
! Add with istart, iend, stride and a vector VALUE updates only the
! entries of the range. Extra entries of VALUE are not used. Add with
! a table of nodal values uses, for each dof, only the rows of the
! nodes of that dof.

PROGRAM main
USE BaseType, ONLY: DOF_
USE BaseType, ONLY: RealVector_
USE DOF_Method, ONLY: DOF_Deallocate => DEALLOCATE
USE DOF_Method, ONLY: DOF_Initiate => Initiate
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: DOF_FMT
USE GlobalData, ONLY: I4B
USE RealVector_Method, ONLY: Add
USE RealVector_Method, ONLY: Initiate
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: range 2:4:2 has 2 entries, VALUE has 3
BLOCK
  TYPE(RealVector_) :: obj
  obj%val = [1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP, 5.0_DFP, 6.0_DFP]
  CALL Add(obj=obj, istart=2_I4B, iend=4_I4B, stride=2_I4B, &
           VALUE=[1.0_DFP, 1.0_DFP, 1.0_DFP], scale=1.0_DFP)
  CALL OK(ALL(obj%val .EQ. [1.0_DFP, 3.0_DFP, 3.0_DFP, 5.0_DFP, &
                            5.0_DFP, 6.0_DFP]), &
          "Add: range shorter than VALUE")
END BLOCK

! Test 2: negative stride, range 5:1:-2 has 3 entries, VALUE has 4
BLOCK
  TYPE(RealVector_) :: obj
  obj%val = [0.0_DFP, 0.0_DFP, 0.0_DFP, 0.0_DFP, 0.0_DFP, 0.0_DFP]
  CALL Add(obj=obj, istart=5_I4B, iend=1_I4B, stride=-2_I4B, &
           VALUE=[1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP], scale=1.0_DFP)
  CALL OK(ALL(obj%val .EQ. [3.0_DFP, 0.0_DFP, 2.0_DFP, 0.0_DFP, &
                            1.0_DFP, 0.0_DFP]), &
          "Add: negative stride, range shorter than VALUE")
END BLOCK

! Test 3: table of all dofs, dofs with different node counts, DOF_FMT
! A has 3 nodes and B has 2 nodes, so vec is [A1, A2, A3, B1, B2].
BLOCK
  TYPE(DOF_) :: dofobj
  TYPE(RealVector_) :: vec
  REAL(DFP) :: table(3, 2)
  CALL DOF_Initiate(obj=dofobj, tNodes=[3_I4B, 2_I4B], names=["A", "B"], &
                    spacecompo=[1_I4B, 1_I4B], timecompo=[1_I4B, 1_I4B], &
                    storagefmt=DOF_FMT)
  CALL Initiate(obj=vec, dofobj=dofobj)
  vec%val = 0.0_DFP
  table(:, 1) = [1.0_DFP, 2.0_DFP, 3.0_DFP]
  table(:, 2) = [10.0_DFP, 20.0_DFP, 30.0_DFP]
  CALL Add(obj=vec, dofobj=dofobj, VALUE=table, scale=1.0_DFP)
  CALL OK(SIZE(vec%val) .EQ. 5, "Add: table, different node counts, size")
  CALL OK(ALL(vec%val .EQ. [1.0_DFP, 2.0_DFP, 3.0_DFP, 10.0_DFP, &
                            20.0_DFP]), &
          "Add: table, different node counts, values")
  CALL DOF_Deallocate(dofobj)
END BLOCK

END PROGRAM main
