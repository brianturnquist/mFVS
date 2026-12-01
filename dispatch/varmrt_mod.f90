!=======================!
!   dispatch : varmrt   !
!=======================!
! DISPATCH $Id$
! Per-variant dispatcher for VARMRT (MOD12 + SP10). Callers import the names
! from this module, so the compiler checks their arguments. Each call goes to
! the implementation that the variant's BINDIMPL routine bound when the
! program or library was loaded (base/blkinit.c runs BLKINIT, which calls it).
! Implementations: VARMRT_CA (CA, OC); VARMRT_CR (CR); VARMRT_EC (EC);
! VARMRT_ON (ON); VARMRT_SN (SN); VARMRT_VBASE (CS, LS, NE); VARMRT_WS (WS).
! VARMRT has implementations with different argument lists, so its name is a
! generic interface with one specific per argument list and no legacy external
! symbol; each variant binds only the specific its implementation has.
module VARMRT_MOD
  implicit none
  private

  public :: VARMRT, VARMRT_ARGS3_BIND, VARMRT_ARGS4_BIND

  abstract interface
    subroutine VARMRT_ARGS3_IFACE(TOKILL,DEBUG,SUMKIL)
      implicit none
      real :: TOKILL
      logical :: DEBUG
      real :: SUMKIL
    end subroutine VARMRT_ARGS3_IFACE
    subroutine VARMRT_ARGS4_IFACE(TOKILL,DEBUG,SUMKIL,DQ10)
      implicit none
      real :: TOKILL
      logical :: DEBUG
      real :: SUMKIL
      real :: DQ10
    end subroutine VARMRT_ARGS4_IFACE
  end interface

  procedure(VARMRT_ARGS3_IFACE), pointer :: VARMRT_ARGS3_IMPL => null()
  procedure(VARMRT_ARGS4_IFACE), pointer :: VARMRT_ARGS4_IMPL => null()

  interface VARMRT
    module procedure VARMRT_ARGS3
    module procedure VARMRT_ARGS4
  end interface

contains

  subroutine VARMRT_ARGS3_BIND(IMPL)
    procedure(VARMRT_ARGS3_IFACE) :: IMPL
    VARMRT_ARGS3_IMPL => IMPL
  end subroutine VARMRT_ARGS3_BIND

  subroutine VARMRT_ARGS3(TOKILL,DEBUG,SUMKIL)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    real :: TOKILL
    logical :: DEBUG
    real :: SUMKIL
    if (.not.associated(VARMRT_ARGS3_IMPL)) call DISPATCH_UNBOUND('VARMRT')
    call VARMRT_ARGS3_IMPL(TOKILL,DEBUG,SUMKIL)
  end subroutine VARMRT_ARGS3

  subroutine VARMRT_ARGS4_BIND(IMPL)
    procedure(VARMRT_ARGS4_IFACE) :: IMPL
    VARMRT_ARGS4_IMPL => IMPL
  end subroutine VARMRT_ARGS4_BIND

  subroutine VARMRT_ARGS4(TOKILL,DEBUG,SUMKIL,DQ10)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    real :: TOKILL
    logical :: DEBUG
    real :: SUMKIL
    real :: DQ10
    if (.not.associated(VARMRT_ARGS4_IMPL)) call DISPATCH_UNBOUND('VARMRT')
    call VARMRT_ARGS4_IMPL(TOKILL,DEBUG,SUMKIL,DQ10)
  end subroutine VARMRT_ARGS4

end module VARMRT_MOD
