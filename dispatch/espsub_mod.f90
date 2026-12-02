!=======================!
!   dispatch : espsub   !
!=======================!
! DISPATCH $Id$
! Per-variant dispatcher for ESPSUB (SP09 + MOD14). Callers import the names
! from this module, so the compiler checks their arguments. Each call goes to
! the implementation that the variant's BINDIMPL routine bound when the program
! or library was loaded (base/blkinit.c runs BLKINIT, which calls it).
! Implementations: ESPSUB_AK (AK); ESPSUB_EM (EM); ESPSUB_ESTB (CI, IE, KT).
! ESPSUB has implementations with different argument lists, so its name is a
! generic interface with one specific per argument list and no legacy external
! symbol; each variant binds only the specific its implementation has.
module ESPSUB_MOD
  implicit none
  private

  public :: ESPSUB, ESPSUB_ARGS0_BIND, ESPSUB_ARGS1_BIND

  abstract interface
    subroutine ESPSUB_ARGS0_IFACE()
      implicit none
    end subroutine ESPSUB_ARGS0_IFACE
    subroutine ESPSUB_ARGS1_IFACE(IFT)
      implicit none
      integer :: IFT
    end subroutine ESPSUB_ARGS1_IFACE
  end interface

  procedure(ESPSUB_ARGS0_IFACE), pointer :: ESPSUB_ARGS0_IMPL => null()
  procedure(ESPSUB_ARGS1_IFACE), pointer :: ESPSUB_ARGS1_IMPL => null()

  interface ESPSUB
    module procedure ESPSUB_ARGS0
    module procedure ESPSUB_ARGS1
  end interface

contains

  subroutine ESPSUB_ARGS0_BIND(IMPL)
    procedure(ESPSUB_ARGS0_IFACE) :: IMPL
    ESPSUB_ARGS0_IMPL => IMPL
  end subroutine ESPSUB_ARGS0_BIND

  subroutine ESPSUB_ARGS0()
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    if (.not.associated(ESPSUB_ARGS0_IMPL)) call DISPATCH_UNBOUND('ESPSUB')
    call ESPSUB_ARGS0_IMPL()
  end subroutine ESPSUB_ARGS0

  subroutine ESPSUB_ARGS1_BIND(IMPL)
    procedure(ESPSUB_ARGS1_IFACE) :: IMPL
    ESPSUB_ARGS1_IMPL => IMPL
  end subroutine ESPSUB_ARGS1_BIND

  subroutine ESPSUB_ARGS1(IFT)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    integer :: IFT
    if (.not.associated(ESPSUB_ARGS1_IMPL)) call DISPATCH_UNBOUND('ESPSUB')
    call ESPSUB_ARGS1_IMPL(IFT)
  end subroutine ESPSUB_ARGS1

end module ESPSUB_MOD
