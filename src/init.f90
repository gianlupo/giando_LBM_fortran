module mod_init
!
use mod_param
implicit none
contains
  !
  subroutine initialize(rho,u,v)
    !
    implicit none
    !
    real(dp), dimension(1:,1:), intent(inout) :: rho
    real(dp), dimension(1:,1:), intent(inout) :: u
    real(dp), dimension(1:,1:), intent(inout) :: v
    !
    integer :: i,j
    real(dp) :: lambda,kappa,y
    !
    rho(:,:) = 1.0_dp
    !
    do j = 1,ny
      do i = 1,nx
        !
        lambda = 1.0_dp*ny
        kappa = 2.0_dp*pi/lambda
        y = (j-0.5)
        u(i,j) = u0*sin(kappa*y)
        v(i,j) = 0.0_dp
        !
      end do
    end do
    !
  end subroutine initialize
  !
end module mod_init
