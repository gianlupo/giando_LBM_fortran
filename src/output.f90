module mod_output
!
use mod_param
implicit none
contains
  !
  subroutine write_field(iter,field,fieldname)
    !
    implicit none
    !
    integer, intent(in) :: iter
    real(dp), dimension(1:,1:), intent(in) :: field
    character(len=*), intent(in) :: fieldname
    !
    integer :: i,j
    character(len=100) :: filename
    character(len=*), parameter :: fmt_file = '(2i10,f20.10)'
    !
    write(filename,'("data/",A,"_",I6.6,".dat")') trim(fieldname), iter
    !
    open(unit=10,file=filename,status='replace')
    !
    do j = 1,ny
      do i = 1,nx
        write(10,fmt_file) i,j,field(i,j)
      end do
    end do
    !
    close(10)
    !
  end subroutine write_field
  !
  subroutine write_0d(iter,time,var,varname)
    !
    implicit none
    !
    integer, intent(in) :: iter
    real(dp), intent(in) :: time
    real(dp), intent(in) :: var
    character(len=*), intent(in) :: varname
    !
    character(len=100) :: filename
    character(len=*), parameter :: fmt_file = '(i10,f20.10,f20.10)'
    !
    write(filename,'("data/",A,".time")') trim(varname)
    !
    open(unit=10,file=filename,position='append')
    !
    write(10,fmt_file) iter,time,var
    !
    close(10)
    !
  end subroutine write_0d
end module mod_output
