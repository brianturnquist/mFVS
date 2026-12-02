!=======================!
!   dispatch : espxcs   !
!=======================!
! DISPATCH $Id$
! Per-variant dispatcher for ESPXCS (SP09 + MOD14). Callers import the names
! from this module, so the compiler checks their arguments. Each call goes to
! the implementation that the variant's BINDIMPL routine bound when the program
! or library was loaded (base/blkinit.c runs BLKINIT, which calls it).
! Implementations: ESPXCS_AK (AK); ESPXCS_EM (EM); ESPXCS_ESTB (CI, IE, KT).
! ESPXCS has implementations with different argument lists, so its name is a
! generic interface with one specific per argument list and no legacy external
! symbol; each variant binds only the specific its implementation has.
module ESPXCS_MOD
  implicit none
  private

  public :: ESPXCS, ESPXCS_ARGS0_BIND, ESPXCS_ARGS1_BIND

  abstract interface
    subroutine ESPXCS_ARGS0_IFACE()
      implicit none
    end subroutine ESPXCS_ARGS0_IFACE
    subroutine ESPXCS_ARGS1_IFACE(IFT)
      implicit none
      integer :: IFT
    end subroutine ESPXCS_ARGS1_IFACE
  end interface

  procedure(ESPXCS_ARGS0_IFACE), pointer :: ESPXCS_ARGS0_IMPL => null()
  procedure(ESPXCS_ARGS1_IFACE), pointer :: ESPXCS_ARGS1_IMPL => null()

  interface ESPXCS
    module procedure ESPXCS_ARGS0
    module procedure ESPXCS_ARGS1
  end interface

contains

  subroutine ESPXCS_ARGS0_BIND(IMPL)
    procedure(ESPXCS_ARGS0_IFACE) :: IMPL
    ESPXCS_ARGS0_IMPL => IMPL
  end subroutine ESPXCS_ARGS0_BIND

  subroutine ESPXCS_ARGS0()
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    if (.not.associated(ESPXCS_ARGS0_IMPL)) call DISPATCH_UNBOUND('ESPXCS')
    call ESPXCS_ARGS0_IMPL()
  end subroutine ESPXCS_ARGS0

  subroutine ESPXCS_ARGS1_BIND(IMPL)
    procedure(ESPXCS_ARGS1_IFACE) :: IMPL
    ESPXCS_ARGS1_IMPL => IMPL
  end subroutine ESPXCS_ARGS1_BIND

  subroutine ESPXCS_ARGS1(IFT)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    integer :: IFT
    if (.not.associated(ESPXCS_ARGS1_IMPL)) call DISPATCH_UNBOUND('ESPXCS')
    call ESPXCS_ARGS1_IMPL(IFT)
  end subroutine ESPXCS_ARGS1

end module ESPXCS_MOD
