!
! D2Q9 LBM
!
program giandoD2Q9lbm
!
use mod_param
use mod_init
use mod_lbm
use mod_bound
use mod_output
!
implicit none
!
! declare
!
real(dp), allocatable, dimension(:,:)   :: rho
real(dp), allocatable, dimension(:,:)   :: u
real(dp), allocatable, dimension(:,:)   :: v
real(dp), allocatable, dimension(:,:,:) :: f
real(dp), allocatable, dimension(:,:,:) :: fstar
real(dp), allocatable, dimension(:,:,:) :: feq
real(dp), allocatable, dimension(:,:)   :: istar
real(dp), allocatable, dimension(:,:)   :: jstar
integer :: iter
real(dp) :: time1,time2,timetot
!
! allocate
!
allocate(rho(1:nx,1:ny))
allocate(u,mold=rho)
allocate(v,mold=rho)
allocate(f(0:8,1:nx,1:ny))
allocate(fstar,mold=f)
allocate(feq,mold=f)
allocate(istar(0:8,1:nx))
allocate(jstar(0:8,1:ny))

! initialize
!
iter = 0
timetot = 0.0_dp
call initialize(rho,u,v)
call equilibrium(rho,u,v,f)
call write_0d(iter,iter*dt_phys,maxval(u)*u0_phys,'u_peak')
call write_0d(iter,iter*dt_phys,0.5*maxval(rho*(u*u+v*v))*u0_phys*u0_phys,'K_peak')
call write_field(iter,rho,'rho')
call write_field(iter,u*u0_phys,'u')
call write_field(iter,v*u0_phys,'v')
call write_field(iter,0.5*(rho*(u*u+v*v))*u0_phys*u0_phys,'K')
!
! march time
!
do iter=1,maxiter
  !
  call cpu_time(time1)
  !
  call periodic_bc(f,fstar)
  !
  call stream(f,fstar)
  !
  call moments(fstar,rho,u,v)
  !
  call equilibrium(rho,u,v,feq)
  !
  call collide(fstar,feq,f)
  !
  call write_0d(iter,iter*dt_phys,maxval(u)*u0_phys,'u_peak')
  call write_0d(iter,iter*dt_phys,0.5*maxval(rho*(u*u+v*v))*u0_phys*u0_phys,'K_peak')
  !
  if (mod(iter,iout) == 0) then
      call write_field(iter,rho,'rho')
      call write_field(iter,u*u0_phys,'u')
      call write_field(iter,v*u0_phys,'v')
      call write_field(iter,0.5*(rho*(u*u+v*v))*u0_phys*u0_phys,'K')
      write(*,*) 'Iteration = ',iter,'/',maxiter
  end if
  !
  call cpu_time(time2)
  timetot = timetot + (time2-time1)
  !
end do
!
deallocate(rho,u,v,f,fstar)
!
print*
print*, 'FINE'
print*
print*, 'Elapsed time: ', timetot, ' s'
print*
!
end program giandoD2Q9lbm
