!===========================!
!   fire/vbase : fmr6htls   !
!===========================!
! FIRE-VBASE $Id$
! Checked home of FMR6HTLS (SP11 + MOD14). Internal callers import it from this
! module, so the compiler checks their arguments; fire/vbase/fmr6htls.f90 keeps
! the legacy external procedure.
module FMR6HTLS_MOD
  implicit none
  private
  public :: FMR6HTLS

contains

  subroutine FMR6HTLS (KSP,X)
    use RANN_MOD, only: RANN
    use DBCHK_MOD, only: DBCHK
    use CONTRL_MOD, only: VARACD, ICYC, JOSTND
    implicit none

    !     CALLED FROM: FMSNAG

    !  Purpose:
    !     This subroutine calculates height loss for a snag record in terms
    !     of the proportion of its current height that is lost.
    !     This is based on the species group.

    !     The calculations are based on work done by Kim Mellen, regional
    !     wildlife ecologist for region 6.

    !  Local variable definitions:
    !     KSP - SPECIES OF SNAG
    !     X - THE PROPORTION OF THE SNAG'S HEIGHT THAT WILL BE LOST.
    !     WSSPEC,BMSPEC,ECSPEC,SOSPEC - THE SPECIES GROUP (1 - 15) FOR EACH SPECIES
    !     IN EACH VARIANT:
    !          1 = cedar
    !          2 = western white pine
    !          3 = western larch
    !          4 = douglas-fir
    !          5 = ponderosa pine
    !          6 = most hardwoods
    !          7 = lodgepole pine
    !          8 = spruce
    !          9 = western hemlock
    !          10 = mountain hemlock
    !          11 = pacific silver fir
    !          12 = white / grand fir
    !          13 = subalpine fir
    !          14 = noble fir
    !          15 = alders

    !     SNHTLS- ARRAY WITH HEIGHT LOSS ESTIMATES FOR EACH SPECIES GROUP
    !     PRHTLS- ARRAY WITH THE PROPORTIONS OF SNAGS THAT ACTUALLY LOSE HEIGHT

    ! Common blocks
    include 'PRGPRM.f90'

    !  Variable declarations.

    ! Variables
    logical :: DEBUG
    integer :: KSP,SPG,I
    integer :: WSSPEC(39),BMSPEC(18),ECSPEC(32),SOSPEC(33)
    real    :: X,Y,SNHTLS(15),PRHTLS(15)

    !  CHECK FOR DEBUG.

    call DBCHK (DEBUG,'FMR6HTLS',8,ICYC)
    if (DEBUG) write(JOSTND,7) ICYC, KSP, VARACD
    7 format(' FMR6HTLS CYCLE=',I2,' KSP=',I5,' VARACD=',A2)

    !  THESE ARE THE WESTSIDE (PN/WC) SPECIES GROUPS (1 - 15) TO USE FOR SNAG HEIGHT LOSS

    data (WSSPEC(I), I = 1, 39) /&
         &11, 12, 12, 13, 12,  8, 14,  1,  1,  8,&
         &7,  5,  2,  2,  5,  4,  1,  1,  9, 10,&
         &15, 15, 15,  6,  6,  6,  6,  6,  1,  3,&
         &2,  7,  1,  6,  6,  6,  6,  6,  6/

    !  THESE ARE THE BM SPECIES GROUPS (1 - 15) TO USE FOR SNAG HEIGHT LOSS

    data (BMSPEC(I), I = 1, 18) /&
         &2,  3,  4, 12, 10,  1,  7,  8, 13,  5,&
         &2,  2,  1,  1,  6,  6,  5,  6/

    !  THESE ARE THE EC SPECIES GROUPS (1 - 15) TO USE FOR SNAG HEIGHT LOSS

    data (ECSPEC(I), I = 1, 32) /&
         &2,  3,  4, 11,  1, 12,  7,  8, 13,  5,&
         &9, 10,  1,  2, 14, 12,  3,  1,  1, 15,&
         &15, 15,  6,  6,  6,  6,  6,  6,  6,  6,&
         &10,  6/

    !  THESE ARE THE SO SPECIES GROUPS (1 - 15) TO USE FOR SNAG HEIGHT LOSS

    data (SOSPEC(I), I = 1, 33) /&
         &2 ,2 ,4 ,12,10,1 ,7 ,8 ,12,5 ,&
         &1 ,12,13,11,14,2 ,3 ,1 ,9 ,1 ,&
         &15,15,15,6 ,6 ,6 ,6 ,6 ,6 ,6 ,&
         &6 ,4 ,6/

    !  PROPORTION OF HEIGHT THAT IS LOST EACH YEAR FOR SNAGS (WHEN THEY ACTUALLY LOSE HEIGHT)

    data (SNHTLS(I), I = 1,15) /&
         &0.141,0.202,0.092,0.219,0.172,0.232,0.139,0.199,0.225,0.262,&
         &0.199,0.277,0.119,0.193,0.287/

    !  PROPORTION OF SNAGS THAT ACTUALLY LOSE HEIGHT

    data (PRHTLS(I), I = 1,15) /&
         &0.059,0.122,0.063,0.075,0.053,0.083,0.057,0.054,0.122,0.106,&
         &0.133,0.072,0.042,0.055,0.150/

    !  DETERMINE THE SPECIES GROUP.

    select case (VARACD)
    case('EC')
       SPG = ECSPEC(KSP)
    case('BM')
       SPG = BMSPEC(KSP)
    case('SO')
       SPG = SOSPEC(KSP)
    case default
       SPG = WSSPEC(KSP)
    end select

    !  DETERMINE THE AMOUNT OF HEIGHT LOSS.

    X = 0.0
    call RANN(Y)
    if (Y .le. PRHTLS(SPG)) then
       X = SNHTLS(SPG)
    end if

    if (DEBUG) write(JOSTND,8) X, Y, SPG
    8 format(' FMR6HTLS X=',F6.2,' Y=',F6.2,' SPG=',I3)

    return
  end subroutine FMR6HTLS

end module FMR6HTLS_MOD
