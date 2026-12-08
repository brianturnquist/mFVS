!=======================!
!   dispatch : forkod   !
!=======================!
! DISPATCH $Id$
! Per-variant dispatcher for FORKOD (MOD12 + SP10). Callers import the names
! from this module, so the compiler checks their arguments. Each call goes to
! the implementation that the variant table binds at selection.
! Implementations: FORKOD_AK (AK); FORKOD_BC (BC); FORKOD_SHARED (BM, CA, CI,
! CR, CS, EC, EM, IE, LS, NC, NE, OC, ON, OP, PN, SO, TT, UT, WC, WS);
! FORKOD_KT (KT); FORKOD_SN (SN). dispatch/forkod_ext.f90 keeps the legacy
! external symbols (FORKOD) for callers outside the model.
module FORKOD_MOD
  implicit none
  private

  public :: FORKOD, FORKOD_BIND

  public :: FORKOD_IFACE

  abstract interface
    subroutine FORKOD_IFACE()
      implicit none
    end subroutine FORKOD_IFACE
  end interface

  procedure(FORKOD_IFACE), pointer :: FORKOD_IMPL => null()

contains

  subroutine FORKOD_BIND(IMPL)
    procedure(FORKOD_IFACE) :: IMPL
    FORKOD_IMPL => IMPL
  end subroutine FORKOD_BIND

  subroutine FORKOD()
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    if (.not.associated(FORKOD_IMPL)) call DISPATCH_UNBOUND('FORKOD')
    call FORKOD_IMPL()
  end subroutine FORKOD

end module FORKOD_MOD
