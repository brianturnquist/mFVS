!=================================================!
!   Compute subsequent and planted tree heights   !
!=================================================!
! AK $Id$
! AK implementation of ESSUBH (SP09 + MOD14), renamed ESSUBH_AK. The AK
! BINDIMPL routine binds it to the dispatcher in dispatch/essubh_mod.f90 when
! the program is loaded; callers use the dispatcher. The bodies are unchanged.
module ESSUBH_AK_MOD
  implicit none
  private
  public :: ESSUBH_AK

contains

  subroutine ESSUBH_AK (I,HHT,DELAY,GENTIM,TRAGE,JOSTND,DEBUG)
    use HTCALC_MOD, only: HTCALC
    implicit none

    !     ASSIGNS HEIGHTS TO SUBSEQUENT AND PLANTED TREE RECORDS
    !     CREATED BY THE ESTABLISHMENT MODEL.
    !     ALL SPECIES EXCEPT OTHER SOFTWOODS AND OTHER HARDWOODS USE
    !     ORIGINAL EQUATION TO ESTIMATE HEIGHT BASED ON TIME AND A
    !     RANDOM NUMBER.
    !     OTHER SOFTWOODS AND OTHER HARDWOODS SET TO MINIMUM HEIGHT.

    !     COMING INTO ESSUBH, TRAGE IS THE AGE OF THE TREE AS SPECIFIED ON
    !     THE PLANT OR NATURAL KEYWORD. LEAVING ESSUBH, TRAGE IS THE NUMBER
    !     BETWEEN PLANTING (OR NATURAL REGENERATION) AND THE END OF THE
    !     CYCLE.  AGE IS TREE AGE UP TO THE TIME REGENT WILL BEGIN GROWING
    !     THE TREE.

    ! Common blocks
    include 'PRGPRM.f90'
    include 'ESCOM2.f90'
    include 'ESCOMN.f90'
    include 'ESHAP.f90'

    !  VARIABLE DEFINITIONS:

    ! SPECIES LIST FOR ALASKA VARIANT.

    ! Number Code  Common Name         FIA  PLANTS Scientific Name
    !   1     SF   Pacific silver fir  011  ABAM   Abies amabilis
    !   2     AF   subalpine fir       019  ABLA   Abies lasiocarpa
    !   3     YC   Alaska cedar        042  CANO9  Callitropsis nootkatensis
    !   4     TA   tamarack            071  LALA   Larix laricina
    !   5     WS   white spruce        094  PIGL   Picea glauca
    !   6     LS   Lutz�s spruce            PILU   Picea lutzii
    !   7     BE   black spruce        095  PIMA   Picea mariana
    !   8     SS   Sitka spruce        098  PISI   Picea sitchensis
    !   9     LP   lodgepole pine      108  PICO   Pinus contorta
    !  10     RC   western redcedar    242  THPL   Thuja plicata
    !  11     WH   western hemlock     263  TSHE   Tsuga heterophylla
    !  12     MH   mountain hemlock    264  TSME   Tsuga mertensiana
    !  13     OS   other softwoods     298  2TN
    !  14     AD   alder species       350  ALNUS  Alnus species
    !  15     RA   red alder           351  ALRU2  Alnus rubra
    !  16     PB   paper birch         375  BEPA   Betula papyrifera
    !  17     AB   Alaska birch        376  BENE4  Betula neoalaskana
    !  18     BA   balsam poplar       741  POBA2  Populus balsamifera
    !  19     AS   quaking aspen       746  POTR5  Populus tremuloides
    !  20     CW   black cottonwood    747  POBAT  Populus trichocarpa
    !  21     WI   willow species      920  SALIX  Salix species
    !  22     SU   Scouler�s willow    928  SASC   Salix scouleriana
    !  23     OH   other hardwoods     998  2TB

    !    I      -- SPECIES NUMBER
    !   BB      -- INTERMEDIATE VARIABLE
    !    X      -- RANDOM NUMBER DRAW
    !  HHT      -- HEIGHT OF BEST TREE

    ! Variables
    logical :: DEBUG

    integer :: I,IAGE,ITIME,N,JOSTND,MODE1

    real    :: AGE,DELAY,GENTIM,HHT,TRAGE
    real    :: H,HTGR,HTMAX

    if (DEBUG)write(JOSTND,*)' IN ESSUBH (1)',' DELAY=',DELAY,' N=',N, &
         & ' TRAGE=',TRAGE,' GENTIM=',GENTIM,' TIME=',TIME

    N = INT(DELAY+0.5)
    if (N.lt.-3) N = -3
    DELAY = real(N)
    ITIME = INT(TIME+0.5)
    if (N.gt.ITIME) DELAY = TIME
    AGE = TIME-DELAY-GENTIM
    IAGE = INT(AGE+0.5)
    if (IAGE.lt.1) IAGE = 1
    AGE = AGE+TRAGE
    if (AGE.lt.1.0) AGE = 1.0
    TRAGE = TIME-DELAY

    !  INITALIZE VARIABLES NEEDED FOR HTCALC
    MODE1 = 1
    HTGR = 0.0
    H = 0.0
    HTMAX = 0.0

    !  CALL HTCALC TO RETRIEVE A HEIGHT BASED ON INPUT AGE AND SITE INDEX
    !  SITE INDEX IS EXTRACTED WITHIN HTCALC
    call HTCALC(MODE1,I,AGE,H,HTMAX,HTGR,JOSTND,DEBUG)
    HHT = H

    if (DEBUG)write(JOSTND,*)' IN ESSUBH (2)',' DELAY=',DELAY,' N=',N, &
         & ' TRAGE=',TRAGE,' GENTIM=',GENTIM,' AGE=',AGE,' TIME=',TIME, &
         & ' IAGE=',IAGE,' ITIME=',ITIME,' HHT=',HHT

    !  HEIGHTS TO TALL, TEMPORARY FIX 12-21-20 MC.
    !  SET HTT TO VALUE IN XMIN

    if (HHT.lt.XMIN(I))HHT = XMIN(I)
    return
  end subroutine ESSUBH_AK

end module ESSUBH_AK_MOD
