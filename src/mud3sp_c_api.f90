!
!     C-compatible API wrapper for mud3sp using iso_c_binding
!
!     This module exposes mud3sp to C/Python callers by:
!     1. Using bind(C) for all exported functions
!     2. Converting C function pointers to Fortran procedure pointers for callbacks
!     3. Using explicit c_double/c_int types (since the library uses -fdefault-real-8)
!
module mud3sp_c_api
   use iso_c_binding
   implicit none
   private

   ! Abstract interfaces for the callback functions
   abstract interface
      subroutine cfx_c_iface(x, cxx, cx, cex) bind(C)
         import :: c_double
         real(c_double), intent(in), value  :: x
         real(c_double), intent(out) :: cxx, cx, cex
      end subroutine

      subroutine cfy_c_iface(y, cyy, cy, cey) bind(C)
         import :: c_double
         real(c_double), intent(in), value  :: y
         real(c_double), intent(out) :: cyy, cy, cey
      end subroutine

      subroutine cfz_c_iface(z, czz, cz, cez) bind(C)
         import :: c_double
         real(c_double), intent(in), value  :: z
         real(c_double), intent(out) :: czz, cz, cez
      end subroutine

      subroutine bndyc_c_iface(kbdy, xory, yorz, alfa, gbdy) bind(C)
         import :: c_int, c_double
         integer(c_int), intent(in), value  :: kbdy
         real(c_double), intent(in), value  :: xory, yorz
         real(c_double), intent(out) :: alfa, gbdy
      end subroutine
   end interface

   ! Module-level procedure pointers for C callbacks
   procedure(cfx_c_iface), pointer, save :: cfx_c_ptr => null()
   procedure(cfy_c_iface), pointer, save :: cfy_c_ptr => null()
   procedure(cfz_c_iface), pointer, save :: cfz_c_ptr => null()
   procedure(bndyc_c_iface), pointer, save :: bndyc_c_ptr => null()

   public :: mud3sp_c, mud3sp_get_work_size

contains

   !---------------------------------------------------------------------------
   ! Wrapper subroutines that forward calls from Fortran mud3sp to C callbacks
   !---------------------------------------------------------------------------
   subroutine cfx_wrapper(x, cxx, cx, cex)
      real, intent(in)  :: x
      real, intent(out) :: cxx, cx, cex
      real(c_double) :: x_c, cxx_c, cx_c, cex_c
      x_c = x
      call cfx_c_ptr(x_c, cxx_c, cx_c, cex_c)
      cxx = cxx_c
      cx  = cx_c
      cex = cex_c
   end subroutine cfx_wrapper

   subroutine cfy_wrapper(y, cyy, cy, cey)
      real, intent(in)  :: y
      real, intent(out) :: cyy, cy, cey
      real(c_double) :: y_c, cyy_c, cy_c, cey_c
      y_c = y
      call cfy_c_ptr(y_c, cyy_c, cy_c, cey_c)
      cyy = cyy_c
      cy  = cy_c
      cey = cey_c
   end subroutine cfy_wrapper

   subroutine cfz_wrapper(z, czz, cz, cez)
      real, intent(in)  :: z
      real, intent(out) :: czz, cz, cez
      real(c_double) :: z_c, czz_c, cz_c, cez_c
      z_c = z
      call cfz_c_ptr(z_c, czz_c, cz_c, cez_c)
      czz = czz_c
      cz  = cz_c
      cez = cez_c
   end subroutine cfz_wrapper

   subroutine bndyc_wrapper(kbdy, xory, yorz, alfa, gbdy)
      integer, intent(in) :: kbdy
      real, intent(in)    :: xory, yorz
      real, intent(out)   :: alfa, gbdy
      integer(c_int)  :: kbdy_c
      real(c_double)  :: xory_c, yorz_c, alfa_c, gbdy_c
      kbdy_c = kbdy
      xory_c = xory
      yorz_c = yorz
      call bndyc_c_ptr(kbdy_c, xory_c, yorz_c, alfa_c, gbdy_c)
      alfa = alfa_c
      gbdy = gbdy_c
   end subroutine bndyc_wrapper

   !---------------------------------------------------------------------------
   ! Query required work array size without solving
   !---------------------------------------------------------------------------
   subroutine mud3sp_get_work_size(iparm, fparm, cfx_func, cfy_func, cfz_func, &
                                    bndyc_func, mgopt, work_length, ierror) bind(C, name='mud3sp_get_work_size')
      use mudpack_sp, only: mud3sp
      integer(c_int), intent(inout) :: iparm(22)
      real(c_double), intent(inout) :: fparm(8)
      type(c_funptr), intent(in), value :: cfx_func, cfy_func, cfz_func, bndyc_func
      integer(c_int), intent(in)    :: mgopt(4)
      integer(c_int), intent(out)   :: work_length
      integer(c_int), intent(out)   :: ierror

      real, allocatable :: work_dummy(:), rhs_dummy(:), phi_dummy(:)
      integer :: nx, ny, nz
      integer :: iparm_f(22), mgopt_f(4), ierror_f
      real    :: fparm_f(8)

      ! Convert C function pointers to Fortran procedure pointers
      call c_f_procpointer(cfx_func, cfx_c_ptr)
      call c_f_procpointer(cfy_func, cfy_c_ptr)
      call c_f_procpointer(cfz_func, cfz_c_ptr)
      call c_f_procpointer(bndyc_func, bndyc_c_ptr)

      ! Copy parameters
      iparm_f = iparm
      fparm_f = fparm
      mgopt_f = mgopt

      ! Set length to 0 to query
      iparm_f(1) = 0
      iparm_f(20) = 0

      nx = iparm_f(14)
      ny = iparm_f(15)
      nz = iparm_f(16)

      allocate(work_dummy(1))
      allocate(rhs_dummy(nx*ny*nz))
      allocate(phi_dummy(nx*ny*nz))
      rhs_dummy = 0.0
      phi_dummy = 0.0

      call mud3sp(iparm_f, fparm_f, work_dummy, cfx_wrapper, cfy_wrapper, cfz_wrapper, &
                  bndyc_wrapper, rhs_dummy, phi_dummy, mgopt_f, ierror_f)

      work_length = iparm_f(21)
      ierror = ierror_f

      deallocate(work_dummy, rhs_dummy, phi_dummy)
   end subroutine mud3sp_get_work_size

   !---------------------------------------------------------------------------
   ! Main C-callable wrapper for mud3sp
   !---------------------------------------------------------------------------
   subroutine mud3sp_c(iparm, fparm, work, cfx_func, cfy_func, cfz_func, &
                       bndyc_func, rhs, phi, mgopt, ierror) bind(C, name='mud3sp_c')
      use mudpack_sp, only: mud3sp
      integer(c_int), intent(inout) :: iparm(22)
      real(c_double), intent(inout) :: fparm(8)
      real(c_double), intent(inout) :: work(*)
      type(c_funptr), intent(in), value :: cfx_func, cfy_func, cfz_func, bndyc_func
      real(c_double), intent(inout) :: rhs(*)
      real(c_double), intent(inout) :: phi(*)
      integer(c_int), intent(in)    :: mgopt(4)
      integer(c_int), intent(out)   :: ierror

      integer :: iparm_f(22), mgopt_f(4), ierror_f
      real    :: fparm_f(8)

      ! Convert C function pointers to Fortran procedure pointers
      call c_f_procpointer(cfx_func, cfx_c_ptr)
      call c_f_procpointer(cfy_func, cfy_c_ptr)
      call c_f_procpointer(cfz_func, cfz_c_ptr)
      call c_f_procpointer(bndyc_func, bndyc_c_ptr)

      ! Copy integer/float parameters (sizes match since -fdefault-real-8
      ! makes Fortran REAL = 8 bytes = c_double, and default INTEGER = c_int)
      iparm_f = iparm
      fparm_f = fparm
      mgopt_f = mgopt

      call mud3sp(iparm_f, fparm_f, work, cfx_wrapper, cfy_wrapper, cfz_wrapper, &
                  bndyc_wrapper, rhs, phi, mgopt_f, ierror_f)

      ! Copy back output parameters
      iparm = iparm_f
      fparm = fparm_f
      ierror = ierror_f

   end subroutine mud3sp_c

end module mud3sp_c_api
