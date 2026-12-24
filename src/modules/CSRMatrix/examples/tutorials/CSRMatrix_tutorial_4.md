# Tutorial 4: several degrees of freedom at each node

Program: [CSRMatrix_tutorial_4.F90](CSRMatrix_tutorial_4.F90)

## Problem

The mesh has three nodes and two elements. Each node has the two components `U1`
and `U2` of a displacement, so the matrix has six rows. The stiffness is 1 for
`U1` and 10 for `U2`, and the coupling of the two is 0.5.

## Two ways to number the rows

| Row | 1 | 2 | 3 | 4 | 5 | 6 |
| --- | --- | --- | --- | --- | --- | --- |
| `FMT_NODES` | `U1` node 1 | `U2` node 1 | `U1` node 2 | `U2` node 2 | `U1` node 3 | `U2` node 3 |
| `FMT_DOF` | `U1` node 1 | `U1` node 2 | `U1` node 3 | `U2` node 1 | `U2` node 2 | `U2` node 3 |

The `DOF_` object stores this choice. Give it to the matrix for the rows and for
the columns:

```fortran
CALL Initiate(obj=dofobj, tNodes=[tNodes], names=["U"], &
              spacecompo=[tdof], timecompo=[1_I4B], storageFMT=storageFMT)
CALL Initiate(obj=obj, nrow=n, ncol=n, idof=dofobj, jdof=dofobj)
```

## Work with node numbers

After this, the routines find the rows and the columns from the node numbers:

- `SetSparsity(obj, row, col)` adds all the degrees of freedom of the nodes.
- `Add` has the argument `storageFMT`. It is the format of the **element
  matrix**, not of the global matrix. The routine converts it.
- `GetValue` reads a value by node and degree of freedom.

```fortran
CALL Add(obj=obj, nodenum=con, VALUE=ke, scale=1.0_DFP, storageFMT=FMT_DOF)
```

## Output

In `FMT_NODES`, the values of a node are together in 2 x 2 blocks:

```text
        rows: U1 U2 of node 1, U1 U2 of node 2, ...       
----------------------------------------------------------
  1.0000    0.5000   -1.0000   -0.5000    0.0000    0.0000
  0.5000   10.0000   -0.5000  -10.0000    0.0000    0.0000
 -1.0000   -0.5000    2.0000    1.0000   -1.0000   -0.5000
 -0.5000  -10.0000    1.0000   20.0000   -0.5000  -10.0000
  0.0000    0.0000   -1.0000   -0.5000    1.0000    0.5000
  0.0000    0.0000   -0.5000  -10.0000    0.5000   10.0000
```

In `FMT_DOF`, the values of a component are together in 3 x 3 blocks:

```text
        rows: U1 of all nodes, then U2 of all nodes       
----------------------------------------------------------
  1.0000   -1.0000    0.0000    0.5000   -0.5000    0.0000
 -1.0000    2.0000   -1.0000   -0.5000    1.0000   -0.5000
  0.0000   -1.0000    1.0000    0.0000   -0.5000    0.5000
  0.5000   -0.5000    0.0000   10.0000  -10.0000    0.0000
 -0.5000    1.0000   -0.5000  -10.0000   20.0000  -10.0000
  0.0000   -0.5000    0.5000    0.0000  -10.0000   10.0000
```

The program reads the value for `U2` of node 1 and `U1` of node 2 from both
matrices. The call is the same, and so is the result, but the position is
different:

| Format | Row, column | Value |
| --- | --- | --- |
| `FMT_NODES` | 2, 3 | -0.5 |
| `FMT_DOF` | 4, 2 | -0.5 |
