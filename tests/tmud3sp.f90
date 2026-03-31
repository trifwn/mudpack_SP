!
!     Test program for mud3sp - 3D separable elliptic PDE solver
!
!     Solves Poisson's equation:  pxx + pyy + pzz = r(x,y,z)
!     on the unit cube [0,1] x [0,1] x [0,1]
!     with Dirichlet boundary conditions.
!
!     Analytic solution: p(x,y,z) = sin(pi*x) * sin(pi*y) * sin(pi*z)
!     RHS: r(x,y,z) = -3*pi^2 * sin(pi*x) * sin(pi*y) * sin(pi*z)
!
module test_callbacks
   implicit none
   real, parameter :: PI = 4.0 * atan(1.0)
contains

   subroutine cofx(x, cxx, cx, cex)
      real, intent(in)  :: x
      real, intent(out) :: cxx, cx, cex
      cxx = 1.0
      cx  = 0.0
      cex = 0.0
   end subroutine cofx

   subroutine cofy(y, cyy, cy, cey)
      real, intent(in)  :: y
      real, intent(out) :: cyy, cy, cey
      cyy = 1.0
      cy  = 0.0
      cey = 0.0
   end subroutine cofy

   subroutine cofz(z, czz, cz, cez)
      real, intent(in)  :: z
      real, intent(out) :: czz, cz, cez
      czz = 1.0
      cz  = 0.0
      cez = 0.0
   end subroutine cofz

   subroutine bndyc(kbdy, xory, yorz, alfa, gbdy)
      integer, intent(in) :: kbdy
      real, intent(in)    :: xory, yorz
      real, intent(out)   :: alfa, gbdy
      ! Not used for Dirichlet (type 1) boundary conditions
      alfa = 0.0
      gbdy = 0.0
   end subroutine bndyc

   function exact_solution(x, y, z) result(p)
      real, intent(in) :: x, y, z
      real :: p
      p = sin(PI*x) * sin(PI*y) * sin(PI*z)
   end function exact_solution

   function rhs_function(x, y, z) result(r)
      real, intent(in) :: x, y, z
      real :: r
      r = -3.0 * PI * PI * sin(PI*x) * sin(PI*y) * sin(PI*z)
   end function rhs_function

end module test_callbacks


program tmud3sp_test
   use mudpack_sp
   use test_callbacks
   implicit none

   integer :: iparm(22), mgopt(4), ierror
   real    :: fparm(8)
   real, allocatable :: work(:), rhs(:), phi(:)

   integer :: ixp, jyq, kzr, iex, jey, kez
   integer :: nx, ny, nz
   real    :: xa, xb, yc, yd, ze, zf
   real    :: dlx, dly, dlz
   real    :: x, y, z
   integer :: i, j, k
   real    :: max_error, error_val
   integer :: length

   ! Grid parameters: nx = ixp * 2^(iex-1) + 1
   ! Choose nx=ny=nz=33: ixp=2, iex=5 -> 2*2^4+1 = 33
   ixp = 2
   jyq = 2
   kzr = 2
   iex = 5
   jey = 5
   kez = 5
   nx = ixp * 2**(iex-1) + 1   ! = 33
   ny = jyq * 2**(jey-1) + 1   ! = 33
   nz = kzr * 2**(kez-1) + 1   ! = 33

   ! Domain: unit cube
   xa = 0.0
   xb = 1.0
   yc = 0.0
   yd = 1.0
   ze = 0.0
   zf = 1.0

   ! Grid spacing
   dlx = (xb - xa) / (nx - 1)
   dly = (yd - yc) / (ny - 1)
   dlz = (zf - ze) / (nz - 1)

   ! Set integer parameters
   iparm = 0
   iparm(1) = 0           ! intl: initialization call
   iparm(2) = 1           ! nxa: Dirichlet at x=xa
   iparm(3) = 1           ! nxb: Dirichlet at x=xb
   iparm(4) = 1           ! nyc: Dirichlet at y=yc
   iparm(5) = 1           ! nyd: Dirichlet at y=yd
   iparm(6) = 1           ! nze: Dirichlet at z=ze
   iparm(7) = 1           ! nzf: Dirichlet at z=zf
   iparm(8) = ixp
   iparm(9) = jyq
   iparm(10) = kzr
   iparm(11) = iex
   iparm(12) = jey
   iparm(13) = kez
   iparm(14) = nx
   iparm(15) = ny
   iparm(16) = nz
   iparm(17) = 0          ! iguess: no initial guess (use FMG)
   iparm(18) = 10         ! maxcy: max multigrid cycles
   iparm(19) = 0          ! method: Gauss-Seidel point relaxation
   iparm(20) = 0          ! length: set to 0 to query required size

   ! Set floating point parameters
   fparm = 0.0
   fparm(1) = xa
   fparm(2) = xb
   fparm(3) = yc
   fparm(4) = yd
   fparm(5) = ze
   fparm(6) = zf
   fparm(7) = 0.0         ! tolmax: no error control (exact number of cycles)

   ! Multigrid options: W(2,1) cycles with cubic interpolation
   mgopt(1) = 2    ! kcycle: W-cycles
   mgopt(2) = 2    ! iprer: 2 pre-relaxation sweeps
   mgopt(3) = 1    ! ipost: 1 post-relaxation sweep
   mgopt(4) = 3    ! intpol: cubic interpolation

   ! Allocate workspace using formula: 7*(nx+2)*(ny+2)*(nz+2)/2 (generous)
   length = 7*(nx+2)*(ny+2)*(nz+2)/2
   iparm(20) = length
   allocate(work(length))

   ! Allocate phi and rhs
   allocate(phi(nx*ny*nz))
   allocate(rhs(nx*ny*nz))

   ! Initialize phi with boundary values (Dirichlet) and zeros elsewhere
   phi = 0.0
   do k = 1, nz
      z = ze + (k-1) * dlz
      do j = 1, ny
         y = yc + (j-1) * dly
         do i = 1, nx
            x = xa + (i-1) * dlx
            ! Set Dirichlet boundary values
            if (i == 1 .or. i == nx .or. j == 1 .or. j == ny .or. k == 1 .or. k == nz) then
               phi((k-1)*nx*ny + (j-1)*nx + i) = exact_solution(x, y, z)
            end if
            ! Set right-hand side
            rhs((k-1)*nx*ny + (j-1)*nx + i) = rhs_function(x, y, z)
         end do
      end do
   end do

   ! First call: discretize (intl=0)
   call mud3sp(iparm, fparm, work, cofx, cofy, cofz, bndyc, rhs, phi, mgopt, ierror)

   write(*,*) 'Required work space length:', iparm(21)

   if (ierror < 0) then
      write(*,*) 'WARNING: mud3sp discretization returned ierror =', ierror
   else if (ierror > 0) then
      write(*,*) 'ERROR: mud3sp discretization failed with ierror =', ierror
      stop 1
   else
      write(*,*) 'mud3sp discretization successful (ierror = 0)'
   end if

   ! Second call: solve (intl=1)
   iparm(1) = 1
   call mud3sp(iparm, fparm, work, cofx, cofy, cofz, bndyc, rhs, phi, mgopt, ierror)

   if (ierror < 0) then
      write(*,*) 'WARNING: mud3sp solve returned ierror =', ierror
   else if (ierror > 0) then
      write(*,*) 'ERROR: mud3sp solve failed with ierror =', ierror
      stop 1
   else
      write(*,*) 'mud3sp solve successful (ierror = 0)'
   end if

   ! Check solution against analytic solution
   max_error = 0.0
   do k = 1, nz
      z = ze + (k-1) * dlz
      do j = 1, ny
         y = yc + (j-1) * dly
         do i = 1, nx
            x = xa + (i-1) * dlx
            error_val = abs(phi((k-1)*nx*ny + (j-1)*nx + i) - exact_solution(x, y, z))
            if (error_val > max_error) max_error = error_val
         end do
      end do
   end do

   write(*,*) 'Maximum absolute error:', max_error

   ! Second-order method on 33x33x33 grid should give error < 1e-3
   if (max_error > 1.0e-3) then
      write(*,*) 'FAIL: Error exceeds tolerance (1.0e-3)'
      stop 1
   else
      write(*,*) 'PASS: Solution verified within tolerance'
   end if

   deallocate(phi, rhs, work)

end program tmud3sp_test
