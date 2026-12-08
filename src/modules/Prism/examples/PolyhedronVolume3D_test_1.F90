!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing PolyhedronVolume3D on a unit cube and a unit prism

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE ReferencePrism_Method, ONLY: GetFaceConnectivity_Prism
USE ReferencePrism_Method, ONLY: PolyhedronVolume3D
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: unit cube, faces listed counter-clockwise seen from outside
BLOCK
  REAL(DFP) :: coord(3, 8), ans
  INTEGER(I4B) :: node(6, 4)
  coord = RESHAPE([0, 0, 0, 1, 0, 0, 1, 1, 0, 0, 1, 0, &
                   0, 0, 1, 1, 0, 1, 1, 1, 1, 0, 1, 1], [3, 8])
  node(1, :) = [1, 4, 3, 2]
  node(2, :) = [5, 6, 7, 8]
  node(3, :) = [1, 2, 6, 5]
  node(4, :) = [2, 3, 7, 6]
  node(5, :) = [3, 4, 8, 7]
  node(6, :) = [4, 1, 5, 8]
  CALL PolyhedronVolume3D(coord=coord, order_max=4, face_num=6, &
                          node=node, node_num=8, order=[4, 4, 4, 4, 4, 4], &
                          ans=ans)
  CALL OK(ABS(ans - 1.0_DFP) .LT. 1.0E-10_DFP, "unit cube volume is 1")
END BLOCK

! Test 2: unit prism, faces from GetFaceConnectivity_Prism
BLOCK
  REAL(DFP) :: coord(3, 6), ans
  INTEGER(I4B) :: con(4, 5), node(5, 4)
  coord = RESHAPE([0, 0, 0, 1, 0, 0, 0, 1, 0, &
                   0, 0, 1, 1, 0, 1, 0, 1, 1], [3, 6])
  CALL GetFaceConnectivity_Prism(con=con)
  node = TRANSPOSE(con)
  CALL PolyhedronVolume3D(coord=coord, order_max=4, face_num=5, &
                          node=node, node_num=6, order=[3, 4, 4, 4, 3], &
                          ans=ans)
  CALL OK(ABS(ans - 0.5_DFP) .LT. 1.0E-10_DFP, "unit prism volume is 0.5")
END BLOCK

! Test 3: scaling all coordinates by 2 scales the volume by 8
BLOCK
  REAL(DFP) :: coord(3, 6), ans
  INTEGER(I4B) :: con(4, 5), node(5, 4)
  coord = 2.0_DFP * RESHAPE([0, 0, 0, 1, 0, 0, 0, 1, 0, &
                             0, 0, 1, 1, 0, 1, 0, 1, 1], [3, 6])
  CALL GetFaceConnectivity_Prism(con=con)
  node = TRANSPOSE(con)
  CALL PolyhedronVolume3D(coord=coord, order_max=4, face_num=5, &
                          node=node, node_num=6, order=[3, 4, 4, 4, 3], &
                          ans=ans)
  CALL OK(ABS(ans - 4.0_DFP) .LT. 1.0E-10_DFP, "scaled prism volume is 4")
END BLOCK

END PROGRAM main
