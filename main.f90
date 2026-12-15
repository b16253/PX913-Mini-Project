PROGRAM main
  USE ISO_FORTRAN_ENV
  USE position !> Dependent on netcdf only
  USE get_args !> Dependent on command_line only

  IMPLICIT NONE

  TYPE(particle), DIMENSION(0:1000) :: position_data
  TYPE(simulation_data) :: simulation_info
  TYPE(initial_data) :: initial_conditions
  REAL(KIND=REAL64) :: initial_x, initial_y, initial_v_x, initial_v_y, x_step, y_step, t_step
  INTEGER :: error
  REAL(KIND=REAL64), DIMENSION(:,:), ALLOCATABLE :: GS_result_x, GS_result_y

  
  !Read initial data (ADD)

  CALL get_initial_pos(initial_x, initial_y, initial_v_x, initial_v_y)

  !> Assigning position initial conditons (position and velocity in x- and y- directions)
  initial_conditions%x0 = initial_x
  initial_conditions%y0 = initial_y
  initial_conditions%v_x0 = initial_v_x
  initial_conditions%v_y0 = initial_v_y

  !> Assigning data for running simulations (dx, dy, dt from problem sheet)
  simulation_info%dx = x_step
  simulation_info%dy = y_step
  simulation_info%dt = t_step

  !Run Gauss-Seidel (ADD)

  !Save Gauss-Seidel results to a .ncdf file (ADD)

  !> Storing Gauss-Seidel results for use in Verlet integrator
  !> IMPORTANT: Do not pass dead border cells into simulation_info
  simulation_info%E_x = GS_result_x
  simulation_info%E_y = GS_result_y

  !> Running Verlet integrator
  CALL run_simulation(position_data, simulation_info, initial_conditions)

  !> Saving results from Verlet integrator to a NetCDF file position.ncdf
  CALL writer_position(position_data, "position", error, simulation_info)

END PROGRAM main 