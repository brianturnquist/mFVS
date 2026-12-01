!============================================!
!   dispatch : dispatch_mod (MOD12 + SP10)   !
!============================================!
! DISPATCH $Id$
! Shared support for the per-variant dispatchers in dispatch/. A dispatcher
! calls the implementation its variant bound at load time; DISPATCH_UNBOUND
! stops the run if a dispatched routine is called before any implementation is
! bound, which would otherwise be a call through a null procedure pointer.
module DISPATCH_MOD
  implicit none
  private
  public :: DISPATCH_UNBOUND

contains

  subroutine DISPATCH_UNBOUND(NAME)
    use, intrinsic :: iso_fortran_env, only: error_unit
    use VARCFG_MOD, only: CFG_VARIANTCD
    implicit none
    character(len=*) :: NAME
    write (error_unit,'(4A)') 'FVS: no implementation of ', NAME,&
         &' is bound for variant ', CFG_VARIANTCD
    error stop
  end subroutine DISPATCH_UNBOUND

end module DISPATCH_MOD
