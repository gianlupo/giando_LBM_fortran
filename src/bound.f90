module mod_bound
!
use mod_param
implicit none
contains
  !
  subroutine periodic_bc(f,fstar)
    !
    implicit none
    ! 
    real(dp), dimension(0:,1:,1:), intent(in) :: f
    real(dp), dimension(0:,1:,1:), intent(inout) :: fstar
    !
    integer :: i,j,istar,jstar,q
    !
    do q = 0,8
      !
      do j = 1,ny
        !
        ! left
        !
        i = 1
        istar = modulo(i - c(q,0) - 1, nx) + 1
        jstar = modulo(j - c(q,1) - 1, ny) + 1
        fstar(q,i,j) = f(q,istar,jstar)
        !
        ! right
        !
        i = nx
        istar = modulo(i - c(q,0) - 1, nx) + 1
        fstar(q,i,j) = f(q,istar,jstar)
      end do
      !
      do i = 2,nx-1
        !
        ! bottom
        !
        j = 1
        istar = modulo(i - c(q,0) - 1, nx) + 1
        jstar = modulo(j - c(q,1) - 1, ny) + 1
        fstar(q,i,j) = f(q,istar,jstar)
        !
        ! top
        !
        j = ny
        jstar = modulo(j - c(q,1) - 1, ny) + 1
        fstar(q,i,j) = f(q,istar,jstar)
      end do
      !
    end do
    !
  end subroutine periodic_bc
  !
end module mod_bound
