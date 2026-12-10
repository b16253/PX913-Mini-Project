MODULE position

  USE ISO_FORTRAN_ENV

  IMPLICIT NONE

  !> Derived type to store the position, as well as both components of velocity and acceleration
  TYPE :: particle
    REAL(KIND=REAL64) :: x, y, v_x, v_y, a_x, a_y  
  END TYPE particle

  !> Derived type to store all data relevent to the simulation
  TYPE :: simulation_data
    REAL(KIND=REAL64) :: dx, dy, dt
    REAL(KIND=REAL64), DIMENSION(:,:), ALLOCATABLE :: E_x, E_y
  END TYPE simulation_data

  CONTAINS

  !> @brief Returns the index of the cell the particle is in when at position (x,y)
  !> @param x Horizontal component of particle position
  !> @param y Vertical component of particle position
  !> @param dx Horixontal grid spacing
  !> @param dy Vertical grid spacing
  !> @param i (i,j) Index of grid cell particle is in
  !> @param j (i,j) Index of grid cell particle is in
  SUBROUTINE which_grid(x, y, sim_data, i, j)
    REAL(KIND=REAL64), INTENT(IN) :: x, y
    TYPE(simulation_data), INTENT(IN) :: sim_data
    INTEGER(KIND=INT32), INTENT(OUT) :: i, j
    
    i = FLOOR((x + 1.0_REAL64)/sim_data%dx) + 1
    j = FLOOR((y + 1.0_REAL64)/sim_data%dy) + 1
  END SUBROUTINE which_grid
  
  !> @brief Takes previous data of particle and returns position in next time step
  !> @param previous Instance of type particle, containing data in previous time step
  !> @param current Instance of type particle, containing data in current time step
  !> @param dt Time step size
  SUBROUTINE update_position(previous, current, sim_data)
    TYPE(particle), INTENT(IN) :: previous
    TYPE(particle), INTENT(INOUT) :: current
    TYPE(simulation_data), INTENT(IN) :: sim_data

    current%x = previous%x + previous%v_x * sim_data%dt + 0.5_REAL64 * previous%a_x * sim_data%dt**2
    current%y = previous%y + previous%v_y * sim_data%dt + 0.5_REAL64 * previous%a_y * sim_data%dt**2
  END SUBROUTINE update_position

  !> @brief Takes current position and returns acceleration in current time step
  !> @param current Instance of type particle, containing data in current time step
  !> @param sim_data Instance of type simulation_data, containing data pertinant to the simulation
  !> @param i Integer to record index of grid square that particle is currently in (i,j)
  !> @param j Integer to record index of grid square that particle is currently in (i,j)
  SUBROUTINE update_acceleration(current, sim_data, i, j)
    TYPE(particle), INTENT(INOUT) :: current
    TYPE(simulation_data), INTENT(IN) :: sim_data
    INTEGER(KIND=INT32) :: i, j

    CALL which_grid(current%x, current%y, sim_data, i, j)

    current%a_x = -sim_data%E_x(i,j)
    current%a_y = -sim_data%E_y(i,j)
  END SUBROUTINE update_acceleration

  !> @brief Takes previous and current data of particle and returns velocity in current time step
  !> @param previous Instance of type particle, containing previous data
  !> @param current Instance of type particle, containing data in current time step
  !> @param sim_data Instance of type simulation_data, containing data pertinant to the simulation
  SUBROUTINE update_velocity(previous, current, sim_data)
    TYPE(particle), INTENT(IN) :: previous
    TYPE(particle), INTENT(INOUT) :: current
    TYPE(simulation_data), INTENT(IN) :: sim_data

    current%v_x = previous%v_x + sim_data%dt * 0.5_REAL64 * (current%a_x + previous%a_x)
    current%v_y = previous%v_y +  sim_data%dt * 0.5_REAL64 * (current%a_y + previous%a_y)
  END SUBROUTINE update_velocity


END MODULE position