MODULE position

  USE ISO_FORTRAN_ENV
  USE netcdf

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

  TYPE :: initial_data
    REAL(KIND=REAL64) :: x0, y0, v_x0, v_y0
  END TYPE initial_data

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
  SUBROUTINE update_acceleration(current, sim_data)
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

  !> @brief Checks validitiy of intial contions and then assigns to entry 0 in results vector
  !> @param results An array of particle types which will store the result of the simulation
  !> @param sim_data Instance of type simulation_data, containing data pertinant to the simulation
  !> @param init_data Instance of type initial_data, containing initial data for the simulation
  !> @param i Integer to record index of grid square that particle is currently in (i,j)
  !> @param j Integer to record index of grid square that particle is currently in (i,j)
  SUBROUTINE assign_IC(results, sim_data, init_data)
    TYPE(particle), INTENT(INOUT), DIMENSION(0:1000) :: results
    TYPE(simulation_data), INTENT(IN) :: sim_data
    TYPE(initial_data), INTENT(IN) :: init_data
    INTEGER(KIND=INT32) :: i, j

    CALL which_grid(init_data%x0, init_data%y0, sim_data, i, j)

    results(0)%x = init_data%x0
    results(0)%y = init_data%y0
    results(0)%v_x = init_data%v_x0
    results(0)%v_y = init_data%v_y0
    results(0)%a_x = -sim_data%E_x(i,j)
    results(0)%a_y = -sim_data%E_y(i,j)
  END SUBROUTINE assign_IC

  !> @brief Combines position, velocity and acceleration upated subroutines to update whole system
  !> @param previous Instance of type particle, containing data in previous time step
  !> @param current Instance of type particle, containing data in current time step
  !> @param sim_data Instance of type simulation_data, containing data pertinant to the simulation
  SUBROUTINE iterate(previous, current, sim_data)
    TYPE(particle), INTENT(IN) :: previous
    TYPE(particle), INTENT(INOUT) :: current
    TYPE(simulation_data), INTENT(IN) :: sim_data

    CALL update_position(previous, current, sim_data)
    CALL update_acceleration(current, sim_data)
    CALL update_velocity(previous, current, sim_data)
  END SUBROUTINE iterate


  !> @brief Runs simulation and stores information on position, velocity and acceleration
  !> @param results An array of particle types which will store the result of the simulation
  !> @param sim_data Instance of type simulation_data, containing data pertinant to the simulation
  !> @param init_data Instance of type initial_data, containing initial data for the simulation
  SUBROUTINE run_simulation(results, sim_data, init_data)
    TYPE(particle), INTENT(INOUT), DIMENSION(0:1000) :: results
    TYPE(simulation_data), INTENT(IN) :: sim_data
    TYPE(initial_data), INTENT(IN) :: init_data
    INTEGER(KIND=INT32) :: step

    CALL assign_IC(results, sim_data, init_data)

    DO step = 1, 1000
      CALL iterate(results(step-1), results(step), sim_data)
    END DO
  END SUBROUTINE run_simulation


  !> @brief To be run after simulation, stores position, velocity and acceleration in ncdf file
  !> @param data An array of particle types which stores the result of the simulation
  !> @param filename String to allocate file name
  !> @param ierr Integer to catch and return netcdf errors
  !> @param sim_data Instance of type simulation_data, containing data pertinant to the simulation
  SUBROUTINE writer_position(data, filename, ierr, sim_data)
    TYPE(particle), INTENT(IN), DIMENSION(0:1000) :: data
    CHARACTER(LEN=*), INTENT(IN):: filename
    INTEGER, INTENT(OUT) :: ierr
    INTEGER :: file_id, time_id, x_id, y_id, v_x_id, v_y_id, a_x_id, a_y_id
    TYPE(simulation_data), INTENT(IN) :: sim_data

    !> Create netcdf file
    ierr = nf90_create(filename, NF90_CLOBBER, file_id)
    IF (ierr /= nf90_noerr) THEN
      PRINT*, TRIM(nf90_strerror(ierr))
      RETURN
    END IF

    !> Define time dimension
    ierr = nf90_def_dim(file_id, "step", 1001, time_id)
    IF (ierr /= nf90_noerr) THEN
      PRINT*, TRIM(nf90_strerror(ierr))
      RETURN
    END IF

    !> Defining variables

    !> x
    ierr = nf90_def_var(file_id, "x", NF90_DOUBLE, time_id, x_id)
    IF (ierr /= nf90_noerr) THEN
      PRINT*, TRIM(nf90_strerror(ierr))
      RETURN
    END IF

    !> y
    ierr = nf90_def_var(file_id, "y", NF90_DOUBLE, time_id, y_id)
    IF (ierr /= nf90_noerr) THEN
      PRINT*, TRIM(nf90_strerror(ierr))
      RETURN
    END IF

    !> v_x
    ierr = nf90_def_var(file_id, "v_x", NF90_DOUBLE, time_id, v_x_id)
    IF (ierr /= nf90_noerr) THEN
      PRINT*, TRIM(nf90_strerror(ierr))
      RETURN
    END IF

    !> v_y
    ierr = nf90_def_var(file_id, "v_y", NF90_DOUBLE, time_id, v_y_id)
    IF (ierr /= nf90_noerr) THEN
      PRINT*, TRIM(nf90_strerror(ierr))
      RETURN
    END IF

    !> a_x
    ierr = nf90_def_var(file_id, "a_x", NF90_DOUBLE, time_id, a_x_id)
    IF (ierr /= nf90_noerr) THEN
      PRINT*, TRIM(nf90_strerror(ierr))
      RETURN
    END IF

    !> a_y
    ierr = nf90_def_var(file_id, "a_y", NF90_DOUBLE, time_id, a_y_id)
    IF (ierr /= nf90_noerr) THEN
      PRINT*, TRIM(nf90_strerror(ierr))
      RETURN
    END IF

    !> Adding attributes

    !> dt
    ierr = nf90_put_att(file_id, NF90_GLOBAL, "dt", sim_data%dt)
    IF (ierr /= nf90_noerr) THEN
      PRINT*, TRIM(nf90_strerror(ierr))
      RETURN
    END IF

    !> dx
    ierr = nf90_put_att(file_id, NF90_GLOBAL, "dx", sim_data%dx)
    IF (ierr /= nf90_noerr) THEN
      PRINT*, TRIM(nf90_strerror(ierr))
      RETURN
    END IF

    !> dy
    ierr = nf90_put_att(file_id, NF90_GLOBAL, "dy", sim_data%dy)
    IF (ierr /= nf90_noerr) THEN
      PRINT*, TRIM(nf90_strerror(ierr))
      RETURN
    END IF

    !> End definition
    ierr = nf90_enddef(file_id)
    IF (ierr /= nf90_noerr) THEN
      PRINT*, TRIM(nf90_strerror(ierr))
      RETURN
    END IF

    !> Store data

    !> x
    ierr = nf90_put_var(file_id, x_id, data%x)
    IF (ierr /= nf90_noerr) THEN
      PRINT*, TRIM(nf90_strerror(ierr))
      RETURN
    END IF

    !> y
    ierr = nf90_put_var(file_id, y_id, data%y)
    IF (ierr /= nf90_noerr) THEN
      PRINT*, TRIM(nf90_strerror(ierr))
      RETURN
    END IF

    !> v_x
    ierr = nf90_put_var(file_id, v_x_id, data%v_x)
    IF (ierr /= nf90_noerr) THEN
      PRINT*, TRIM(nf90_strerror(ierr))
      RETURN
    END IF

    !> v_y
    ierr = nf90_put_var(file_id, v_y_id, data%v_y)
    IF (ierr /= nf90_noerr) THEN
      PRINT*, TRIM(nf90_strerror(ierr))
      RETURN
    END IF

    !> a_x
    ierr = nf90_put_var(file_id, a_x_id, data%a_x)
    IF (ierr /= nf90_noerr) THEN
      PRINT*, TRIM(nf90_strerror(ierr))
      RETURN
    END IF

    !> a_y
    ierr = nf90_put_var(file_id, a_y_id, data%a_y)
    IF (ierr /= nf90_noerr) THEN
      PRINT*, TRIM(nf90_strerror(ierr))
      RETURN
    END IF

    !> Close fule
    ierr = nf90_close(file_id)
    IF (ierr /= nf90_noerr) THEN
      PRINT*, TRIM(nf90_strerror(ierr))
      RETURN
    END IF
  END SUBROUTINE writer_position
  
END MODULE position