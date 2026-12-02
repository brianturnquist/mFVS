!=======================!
!   dispatch : espadv   !
!=======================!
! DISPATCH $Id$
! Per-variant dispatcher for ESPADV (SP09 + MOD14). Callers import the names
! from this module, so the compiler checks their arguments. Each call goes to
! the implementation that the variant's BINDIMPL routine bound when the program
! or library was loaded (base/blkinit.c runs BLKINIT, which calls it).
! Implementations: ESPADV_AK (AK); ESPADV_CI (CI); ESPADV_EM (EM); ESPADV_IE
! (IE); ESPADV_KT (KT). ESPADV has implementations with different argument
! lists, so its name is a generic interface with one specific per argument list
! and no legacy external symbol; each variant binds only the specific its
! implementation has.
module ESPADV_MOD
  implicit none
  private

  public :: ESPADV, ESPADV_ARGS0_BIND, ESPADV_ARGS1_BIND

  abstract interface
    subroutine ESPADV_ARGS0_IFACE()
      implicit none
    end subroutine ESPADV_ARGS0_IFACE
    subroutine ESPADV_ARGS1_IFACE(IFT)
      implicit none
      integer :: IFT
    end subroutine ESPADV_ARGS1_IFACE
  end interface

  procedure(ESPADV_ARGS0_IFACE), pointer :: ESPADV_ARGS0_IMPL => null()
  procedure(ESPADV_ARGS1_IFACE), pointer :: ESPADV_ARGS1_IMPL => null()

  interface ESPADV
    module procedure ESPADV_ARGS0
    module procedure ESPADV_ARGS1
  end interface

contains

  subroutine ESPADV_ARGS0_BIND(IMPL)
    procedure(ESPADV_ARGS0_IFACE) :: IMPL
    ESPADV_ARGS0_IMPL => IMPL
  end subroutine ESPADV_ARGS0_BIND

  subroutine ESPADV_ARGS0()
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    if (.not.associated(ESPADV_ARGS0_IMPL)) call DISPATCH_UNBOUND('ESPADV')
    call ESPADV_ARGS0_IMPL()
  end subroutine ESPADV_ARGS0

  subroutine ESPADV_ARGS1_BIND(IMPL)
    procedure(ESPADV_ARGS1_IFACE) :: IMPL
    ESPADV_ARGS1_IMPL => IMPL
  end subroutine ESPADV_ARGS1_BIND

  subroutine ESPADV_ARGS1(IFT)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    integer :: IFT
    if (.not.associated(ESPADV_ARGS1_IMPL)) call DISPATCH_UNBOUND('ESPADV')
    call ESPADV_ARGS1_IMPL(IFT)
  end subroutine ESPADV_ARGS1

end module ESPADV_MOD
