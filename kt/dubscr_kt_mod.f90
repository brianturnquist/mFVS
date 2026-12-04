!====================================================!
!   Estimate missing and regeneration crown ratios   !
!====================================================!
! KT $Id$
! KT implementation of DUBSCR (MOD12 + SP10), renamed DUBSCR_KT. The KT
! BINDIMPL routine binds it to the dispatcher in dispatch/dubscr_mod.f90 when
! the program is loaded; callers use the dispatcher. The bodies are unchanged.
module DUBSCR_KT_MOD
  use NATIVE_EXTENTS_MOD, only: MAXSP_TABLE => MAXSP_KT
  implicit none
  private
  public :: DUBSCR_KT

contains

  subroutine DUBSCR_KT(ISPC,D,H,BA,CR)
    use BACHLO_MOD, only: BACHLO
    use RANN_MOD, only: RANN
    use CONTRL_MOD, only: DGSD
    implicit none

    !  THIS SUBROUTINE CALCULATES CROWN RATIOS FOR TREES INSERTED BY
    !  THE REGENERATION ESTABLISHMENT MODEL.  IT ALSO DUBS CROWN RATIOS
    !  FOR TREES IN THE INVENTORY THAT ARE MISSING CROWN RATIO
    !  MEASUREMENTS AND ARE LESS THAN 3.0 INCHES DBH.  FINALLY, IT IS
    !  USED TO REPLACE CROWN RATIO ESTIMATES FOR ALL TREES THAT
    !  CROSS THE THRESHOLD BETWEEN THE SMALL AND LARGE TREE MODELS.

    ! Common blocks
    include 'PRGPRM.f90'

    ! Variables
    real    :: BCR0(MAXSP),BCR1(MAXSP),BCR2(MAXSP),BCR3(MAXSP),CRSD(MAXSP)
    real    :: CR,BA,H,D,SD,FCR
    integer :: ISPC
    data BCR0(1:MAXSP_TABLE)/&
         &-0.44316,-0.83965,-0.89122,-0.62646,-0.49548, 0.11847,&
         &-0.32466,-0.92007,-0.89014,-0.17561,-0.49548/
    data BCR1(1:MAXSP_TABLE)/&
         &-0.48446,-0.16106,-0.18082,-0.06141, 0.00012,-0.39305,&
         &-0.20108,-0.22454,-0.18026,-0.33847, 0.00012/
    data BCR2(1:MAXSP_TABLE)/&
         &0.05825, 0.04161, 0.05186, 0.02360, 0.00362, 0.02783,&
         &0.04219, 0.03248, 0.02233, 0.05699, 0.00362/
    data BCR3(1:MAXSP_TABLE)/&
         &0.00513, 0.00602, 0.00454, 0.00505, 0.00456, 0.00626,&
         &0.00436, 0.00620, 0.00614, 0.00692, 0.00456/
    data CRSD(1:MAXSP_TABLE)/&
         &0.9476,  0.7396,  0.8706,  0.9203,  0.9450,  0.8012,&
         &0.7707,  0.9721,  0.8871,  0.8866,  0.9450/

    !  EXPECTED CROWN RATIO IS A FUNCTION OF SPECIES, DBH, HEIGHT, AND
    !  BASAL AREA.  THE MODEL IS BASED ON THE LOGISTIC FUNCTION,
    !  AND RETURNS A VALUE BETWEEN ZERO AND ONE.

    CR = BCR0(ISPC) + BCR1(ISPC)*D + BCR2(ISPC)*H + BCR3(ISPC)*BA

    !  A RANDOM ERROR IS ASSIGNED TO THE CROWN RATIO PREDICTION
    !  PRIOR TO THE LOGISTIC TRANSFORMATION.  LINEAR REGRESSION
    !  WAS USED TO FIT THE MODEL AND THE ELEMENTS OF CRSD ARE THE
    !  STANDARD ERRORS FOR THE LINEARIZED MODEL BY SPECIES.

    SD = CRSD(ISPC)
    10 continue
    FCR = 0.0
    if (DGSD.ge.1.0) FCR = BACHLO(0.0,SD,RANN)
    if (ABS(FCR).gt.SD) go to 10
    if (ABS(CR+FCR).ge.86.)CR = 86.
    CR = 1.0/(1.0 + EXP(CR+FCR))
    if (CR.lt.0.05) CR = 0.05
    if (CR.gt.0.95) CR = 0.95
    return
  end subroutine DUBSCR_KT

end module DUBSCR_KT_MOD
