module mod_lbm
!
use mod_param
implicit none
contains
  !
  subroutine equilibrium(rho,u,v,feq)
    !
    implicit none
    !
    real(dp), dimension(1:,1:),    intent(in)  :: rho,u,v
    real(dp), dimension(0:,1:,1:), intent(inout) :: feq
    !
    integer :: i,j,q
    real(dp) :: cu,uu
    !
    do q = 0,8
      do j = 1,ny
        do i = 1,nx
          cu = c(q,0)*u(i,j) + c(q,1)*v(i,j)
          uu = u(i,j)*u(i,j) + v(i,j)*v(i,j)
          feq(q,i,j) = w(q)*rho(i,j)*(1.0_dp+3.0_dp*cu+4.5_dp*cu*cu-1.5_dp*uu)
        end do
      end do
    end do
    !
  end subroutine equilibrium
  !
  subroutine stream(f,fstar)
    !
    implicit none
    !
    real(dp), dimension(0:,1:,1:), intent(in) :: f
    real(dp), dimension(0:,1:,1:), intent(inout) :: fstar
    !
    integer :: i,j,istar,jstar,q
    !
    do q = 0,8
      do j = 2,ny-1
        do i = 2,nx-1
          istar = i-c(q,0)
          jstar = j-c(q,1)
          fstar(q,i,j) = f(q,istar,jstar)
        end do
      end do
    end do
  !
  end subroutine stream
  !
  subroutine moments(fstar,rho,u,v)
    !
    implicit none
    !
    real(dp), dimension(0:,1:,1:), intent(in)  :: fstar
    real(dp), dimension(1:,1:),    intent(inout) :: rho
    real(dp), dimension(1:,1:),    intent(inout) :: u
    real(dp), dimension(1:,1:),    intent(inout) :: v
    !
    integer :: i,j
    real(dp) :: den
    !
    do j = 1,ny
      do i = 1,nx
        den = sum(fstar(:,i,j))
        rho(i,j) = den
        u(i,j) = dot_product(c(:,0),fstar(:,i,j))/den
        v(i,j) = dot_product(c(:,1),fstar(:,i,j))/den
      end do
    end do
    !
  end subroutine moments
  !
  subroutine collide(fstar,feq,f)
    !
    implicit none
    !
    real(dp), dimension(0:,1:,1:), intent(in)  :: fstar
    real(dp), dimension(0:,1:,1:), intent(in)  :: feq
    real(dp), dimension(0:,1:,1:), intent(inout) :: f
    !
    integer :: i,j,q
    real(dp) :: taui
    !
    taui = 1.0_dp/tau
    !
    do q = 0,8
      do j = 1,ny
        do i = 1,nx
          f(q,i,j) = fstar(q,i,j) - taui*(fstar(q,i,j)-feq(q,i,j))
        end do
      end do
    end do
    !
  end subroutine collide
  !
end module mod_lbm
