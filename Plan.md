**Plan**

Lynn - Gauss-Seidel and Python, NetCDF (A, B, C, D)
Ben - Position, shell, NetCDF (E, F, G) 

This will be two separate NetCDF files.

For reals use `KIND=REAL64`
For integers use `KIND=INT32`

`E_x`, `E_y` for electric field

move_particle will return array of types called `particle`:
- `particle%x` and `particle%y` for position
- `particle%v_x` and `particle%v_y` for velocity
- `particle%a_x` and `particle%a_y` for acceleration

*MISTAKE:*
Document reads as:
`cell_x = FLOOR((part_x - 1.0_dp)/dx) + 1`
`cell_y = FLOOR((part_y - 1.0_dp)/dy) + 1`
Should read as:
`cell_x = FLOOR((part_x + 1.0_dp)/dx) + 1`
`cell_y = FLOOR((part_y + 1.0_dp)/dy) + 1`



