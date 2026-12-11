!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: Testing GetValue, limits and lengths of boxes read from TOML

PROGRAM main
USE BaseType, ONLY: BoundingBox_
USE BoundingBox_Method, ONLY: GetValue
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
USE tomlf, ONLY: toml_loads
USE tomlf, ONLY: toml_table
IMPLICIT NONE

CHARACTER(*), PARAMETER :: nl = NEW_LINE("a")

! Test 1: each key fills its own limit, and the lengths match the limits
BLOCK
  TYPE(toml_table), ALLOCATABLE :: table
  TYPE(BoundingBox_) :: obj
  CALL toml_loads(table, &
                  "xmin = -1.0"//nl//"xmax = 1.0"//nl// &
                  "ymin = 2.0"//nl//"ymax = 5.0"//nl// &
                  "zmin = 10.0"//nl//"zmax = 14.0"//nl)
  CALL GetValue(table=table, key="", VALUE=obj)
  CALL OK(isSame(obj%box(1, 1:3), [-1.0_DFP, 2.0_DFP, 10.0_DFP]), &
          "GetValue r0: lower limits")
  CALL OK(isSame(obj%box(2, 1:3), [1.0_DFP, 5.0_DFP, 14.0_DFP]), &
          "GetValue r0: upper limits")
  CALL OK(isSame(obj%l(1:3), [2.0_DFP, 3.0_DFP, 4.0_DFP]), &
          "GetValue r0: lengths")
END BLOCK

! Test 2: the same for the boxes of an array
BLOCK
  TYPE(toml_table), ALLOCATABLE :: table
  TYPE(BoundingBox_), ALLOCATABLE :: obj(:)
  CALL toml_loads(table, &
                  "boxes = [" //nl// &
                  "{xmin=0.0, xmax=1.0, ymin=2.0, ymax=3.0, " // &
                  "zmin=4.0, zmax=5.0}," //nl// &
                  "{xmin=-1.0, xmax=1.0, ymin=2.0, ymax=5.0, " // &
                  "zmin=10.0, zmax=14.0}" //nl// "]"//nl)
  CALL GetValue(table=table, key="boxes", VALUE=obj)
  CALL OK(isSame(obj(1)%box(1, 1:3), [0.0_DFP, 2.0_DFP, 4.0_DFP]) .AND. &
          isSame(obj(1)%box(2, 1:3), [1.0_DFP, 3.0_DFP, 5.0_DFP]), &
          "GetValue r1: limits of the first box")
  CALL OK(isSame(obj(2)%box(1, 1:3), [-1.0_DFP, 2.0_DFP, 10.0_DFP]) .AND. &
          isSame(obj(2)%box(2, 1:3), [1.0_DFP, 5.0_DFP, 14.0_DFP]), &
          "GetValue r1: limits of the second box")
END BLOCK

CONTAINS

PURE FUNCTION isSame(a, b) RESULT(ans)
  REAL(DFP), INTENT(IN) :: a(:)
  !! Computed values
  REAL(DFP), INTENT(IN) :: b(:)
  !! Expected values
  LOGICAL(LGT) :: ans
  !! True if the values are equal up to a tolerance
  ans = ALL(ABS(a - b) .LT. 1.0E-12_DFP)
END FUNCTION isSame

END PROGRAM main
