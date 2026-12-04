!=====================!
!   Reset stand age   !
!=====================!
! BASE $Id$
! Checked home of RESAGE (MOD13c). Internal callers import it from this module,
! so the compiler checks its arguments; base/resage.f90 keeps the legacy
! external procedure.
module RESAGE_MOD
  implicit none
  private
  public :: RESAGE

contains

  subroutine RESAGE
    use OPFIND_MOD, only: OPFIND, OPGET, OPDONE
    use PLOT_MOD, only: IAGE
    use CONTRL_MOD, only: ICYC, IY
    implicit none

    !     RESAGE RESETS THE AGE OF THE STAND TO THE VALUE SPECIFIED
    !     BY KEYWORD. THIS ROUTINE IS CALLED FROM MAIN AFTER THE CALL
    !     TO DISPLY AND THE REGENERATION/ESTABLISHMENT SYSTEM.

    ! Common blocks
    include 'PRGPRM.f90'

    ! Variables
    integer :: MYACT2(1)
    real    :: PRMS(1)
    integer :: NTODO,KDT,NP,IACTK,IDT
    data MYACT2/443/

    !     PROCESS RESETAGE KEYWORD

    call OPFIND (1,MYACT2,NTODO)
    if (NTODO.le.0) return
    KDT = IY(ICYC+1)-1
    call OPGET (NTODO,1,IDT,IACTK,NP,PRMS)
    if (IACTK.lt.0) return
    call OPDONE (NTODO,KDT)
    IAGE = IFIX(PRMS(1))-IDT+IY(1)

    return
  end subroutine RESAGE

end module RESAGE_MOD
