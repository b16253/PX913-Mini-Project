MODULE position

  USE ISO_FORTRAN_ENV

  IMPLICIT NONE

  !> Derived type to store the position, as well as both components of velocity and acceleration
  TYPE :: particle
    REAL(KIND=REAL64) :: x, y, v_x, v_y, a_x, a_y  
  END TYPE particle

  CONTAINS

  !> @brief Returns the index of the cell for 
  FUNCTION which_grid(x,y,dx,dy)
    REAL(KIND=REAL64), INTENT(IN) :: x, y, dx, dy
    INTEGER(KIND=INT32), DIMENSION(2) :: which_grid

    which_grid(1) = FLOOR((x + 1.0_REAL64)/dx) + 1
    which_grid(2) = FLOOR((y + 1.0_REAL64)/dy) + 1
  END FUNCTION which_grid
  
  ! FUNCTION update_position()

  ! END FUNCTION update_position

END MODULE position