!=================!
!   so : avht40   !
!=================!
! SO $Id$
! Checked home of AVHT40 (MOD12f). Internal callers import it from this
! module, so the compiler checks their arguments; so/avht40.f90 keeps the
! legacy external procedure.
module AVHT40_MOD
  use VARCFG_MOD, only: CFG_LMETRICVAR
  implicit none
  private
  public :: AVHT40

contains

  subroutine AVHT40
    use METRIC_MOD, only: HATOACR
    use ARRAYS_MOD, only: HT, IND, PROB
    use PLOT_MOD, only: AVH
    use CONTRL_MOD, only: ITRN
    implicit none

    !  THIS SUBROUTINE IS USED TO CALCULATE THE AVERAGE HEIGHT
    !  OF THE 40 TPA OF LARGEST DIAMETER.

    ! Common blocks
    include 'PRGPRM.f90'

    ! Variables
    integer :: I,II
    real    :: SSUMN,P
    real :: TARG

    AVH = 0.
    if (ITRN.le.0) goto 70
    SSUMN = 0.
    if (CFG_LMETRICVAR) then
       TARG = 100.0/HAtoACR ! METRIC VERSION = 40.47/AC
    end if
    do I = 1,ITRN
       II = IND(I)
       P = PROB(II)
       if (CFG_LMETRICVAR) then
          if (SSUMN+P.gt.TARG) P = TARG-SSUMN
       else
          if (SSUMN+P.gt.40.0) P = 40.0-SSUMN
       end if
       SSUMN = SSUMN+P
       AVH = AVH+HT(II)*P
       if (CFG_LMETRICVAR) then
          if (SSUMN.ge.TARG) go to 65
       else
          if (SSUMN.ge.40.0) go to 65
       end if
       60 continue
    end do
    65 continue
    if (SSUMN .gt.0.) AVH = AVH/SSUMN
    70 continue
    return
  end subroutine AVHT40

end module AVHT40_MOD
