module mod_param
!
implicit none
!
! precision
!
integer, parameter :: dp = kind(1.0d0)
!
! Pi
!
real(dp), parameter :: pi = acos(-1.0_dp)
!
! D2Q9 weights
!
real(dp), parameter :: w(0:8) = ([4.0_dp/9.0_dp,  &
                                  1.0_dp/9.0_dp,  &
                                  1.0_dp/9.0_dp,  &
                                  1.0_dp/9.0_dp,  &
                                  1.0_dp/9.0_dp,  &
                                  1.0_dp/36.0_dp, &
                                  1.0_dp/36.0_dp, &
                                  1.0_dp/36.0_dp, &
                                  1.0_dp/36.0_dp])
!
! D2Q9 velocities
!
integer, parameter :: c(0:8,0:1) = transpose(reshape(([0,  0, &
                                                       1,  0, &
                                                       0,  1, &
                                                      -1,  0, &
                                                       0, -1, &
                                                       1,  1, &
                                                      -1,  1, &
                                                      -1, -1, &
                                                       1, -1] ), (/2,9/)))
!
! relaxation time
!
real(dp), parameter :: tau = 1.0_dp
!
! lattice parameters
!
integer, parameter ::  nx = 200
integer, parameter ::  ny = 100
real(dp), parameter :: u0 = 1.0_dp
!                      dx = 1.
!                      dy = 1.
!                      dt = 1. 
! 
!
! physical parameters
!
real(dp), parameter :: lx_phys = 200.
real(dp), parameter :: ly_phys = 100.
real(dp), parameter :: dx_phys = lx_phys/nx
real(dp), parameter :: dy_phys = ly_phys/ny
real(dp), parameter :: u0_phys = 1.0_dp
real(dp), parameter :: dt_phys = dx_phys/u0_phys
!
! maximum iterations
!
integer, parameter :: maxiter = 5000
!
! output every iout iterations
!
integer, parameter :: iout = 1000
!
end module mod_param
