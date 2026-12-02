!=======================!
!   dispatch : esprep   !
!=======================!
! DISPATCH $Id$
! Per-variant dispatcher for ESPREP (SP09 + MOD14). Callers import the names
! from this module, so the compiler checks their arguments. Each call goes to
! the implementation that the variant's BINDIMPL routine bound when the program
! or library was loaded (base/blkinit.c runs BLKINIT, which calls it).
! Implementations: ESPREP_AK (AK); ESPREP_ESTB (CI, EM, IE, KT); ESPREP_STRP
! (BC, BM, CA, CR, CS, EC, LS, NC, NE, OC, ON, OP, PN, SN, SO, TT, UT, WC, WS).
! ESPREP has implementations with different argument lists, so its name is a
! generic interface with one specific per argument list and no legacy external
! symbol; each variant binds only the specific its implementation has.
module ESPREP_MOD
  implicit none
  private

  public :: ESPREP, ESPREP_ARGS3_BIND, ESPREP_ARGS4_BIND

  abstract interface
    subroutine ESPREP_ARGS3_IFACE(PNONE,PMECH,PBURN)
      implicit none
      real :: PNONE
      real :: PMECH
      real :: PBURN
    end subroutine ESPREP_ARGS3_IFACE
    subroutine ESPREP_ARGS4_IFACE(ISER,PNONE,PMECH,PBURN)
      implicit none
      integer :: ISER
      real :: PNONE
      real :: PMECH
      real :: PBURN
    end subroutine ESPREP_ARGS4_IFACE
  end interface

  procedure(ESPREP_ARGS3_IFACE), pointer :: ESPREP_ARGS3_IMPL => null()
  procedure(ESPREP_ARGS4_IFACE), pointer :: ESPREP_ARGS4_IMPL => null()

  interface ESPREP
    module procedure ESPREP_ARGS3
    module procedure ESPREP_ARGS4
  end interface

contains

  subroutine ESPREP_ARGS3_BIND(IMPL)
    procedure(ESPREP_ARGS3_IFACE) :: IMPL
    ESPREP_ARGS3_IMPL => IMPL
  end subroutine ESPREP_ARGS3_BIND

  subroutine ESPREP_ARGS3(PNONE,PMECH,PBURN)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    real :: PNONE
    real :: PMECH
    real :: PBURN
    if (.not.associated(ESPREP_ARGS3_IMPL)) call DISPATCH_UNBOUND('ESPREP')
    call ESPREP_ARGS3_IMPL(PNONE,PMECH,PBURN)
  end subroutine ESPREP_ARGS3

  subroutine ESPREP_ARGS4_BIND(IMPL)
    procedure(ESPREP_ARGS4_IFACE) :: IMPL
    ESPREP_ARGS4_IMPL => IMPL
  end subroutine ESPREP_ARGS4_BIND

  subroutine ESPREP_ARGS4(ISER,PNONE,PMECH,PBURN)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    integer :: ISER
    real :: PNONE
    real :: PMECH
    real :: PBURN
    if (.not.associated(ESPREP_ARGS4_IMPL)) call DISPATCH_UNBOUND('ESPREP')
    call ESPREP_ARGS4_IMPL(ISER,PNONE,PMECH,PBURN)
  end subroutine ESPREP_ARGS4

end module ESPREP_MOD
