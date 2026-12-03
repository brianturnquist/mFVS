!================================================!
!   Initialize model coefficients and defaults   !
!================================================!
! NC $Id$
subroutine BLKDAT_NC
  use NATIVE_EXTENTS_MOD, only: MAXSP_TABLE => MAXSP_NC, &
       &NSPSPE_TABLE => NSPSPE_NC, MXFRCDS_TABLE => MXFRCDS_NC
  !  FORMERLY BLOCK DATA BLKDAT (SP07): ITS DATA STATEMENTS ARE NOW
  !  ASSIGNMENTS, RUN ONCE PER PROCESS BY THE VARIANT'S BLKINIT.
  implicit none

  !     SEE **MAIN** FOR DICTIONARY OF VARIABLE NAMES.

  ! Common blocks
  include 'PRGPRM.f90'
  include 'COEFFS.f90'
  include 'CONTRL.f90'
  include 'ECON.f90'
  include 'ESCOMN.f90'
  include 'HTCAL.f90'
  include 'KEYCOM.f90'
  include 'PDEN.f90'
  include 'PLOT.f90'
  include 'RANCOM.f90'
  include 'SCREEN.f90'
  include 'VARCOM.f90'
  include 'FVSSTDCM.f90'

  !     TYPE DECLARATIONS AND COMMON STATEMENT FOR CONTROL VARIABLES.

  COR2 = 1.
  HCOR2 = 1.
  RCOR2 = 1.0
  BKRAT = 0.

  TREFMT = '(I4,T1,I7,F6.0,I1,A3,F4.1,F3.1,2F3.0,F4.1,I1,3(I2,I2),2I1,I2,2I3,&
       &2I1,F3.0)'

  YR = 5.0
  IRECNT = 0
  ICCODE = 0

  IREAD = 15
  ISTDAT = 2
  JOLIST = 3
  JOSTND = 16
  JOSUM = 4
  JOTREE = 8

  !     DATA STATEMENT FOR ESCOMN

  XMIN(1:MAXSP_TABLE) = [real :: 1., 1., 1., .5, 1., .5, .5, 1., .5, 1., 1., 1.]

  DBHMID = [real :: 1.0,3.0,5.0,7.0,9.0,12.0,16.0,20.0,24.0,28.0]
  ISPSPE(1:NSPSPE_TABLE) = [integer :: 5,7,8,12]
  BNORML = [real :: spread(1.0,1,3),1.046,1.093,1.139,1.186,1.232,&
       &1.278,1.325,1.371,1.418,1.464,1.510,1.557,1.603,1.649,1.696,&
       &1.742,1.789]
  HHTMAX(1:MAXSP_TABLE) = [real :: 27., 31., 25., 25., 26., 24., 28., 20.,&
       &20., 18., 26., 25.]
  IFORCD(1:MXFRCDS_TABLE) = [integer :: 103,104,105,106,621,110,113,114,116,117,&
       &118,109,111,112,412,402,108,102,115,  0]
  IFORST(1:MXFRCDS_TABLE) = [integer :: 3,  4,  5,  4,  7, 10,  4, 14, 16, 17,&
       &4,  9, 11, 12, 19, 20, 11,  9, 12,  4]

  !     OCURHT ZEROES OUT PROBABILITIES WHICH CANNOT OCCUR BY DEFINITION.
  OCURHT(1:16,1:2) = reshape([real :: &
       &0.0,0.0,0.0,0.0,1.0,1.0,1.0,1.0,1.0,1.0,0.0,1.0,1.0,0.0,1.0,0.0,&
       &spread(1.0,1,13),                                             0.0,1.0,0.0], shape(OCURHT(1:16,1:2)))
  OCURHT(1:16,3:4) = reshape([real :: &
       &spread(1.0,1,15), 0.0,&
       &0.0,0.0,0.0,0.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,0.0], shape(OCURHT(1:16,3:4)))
  OCURHT(1:16,5:6) = reshape([real :: &
       &spread(0.0,1,9),1.0,spread(0.0,1,6),&
       &0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,1.0,1.0,0.0,0.0,0.0,0.0,0.0,0.0], shape(OCURHT(1:16,5:6)))
  OCURHT(1:16,7:8) = reshape([real :: &
       &spread(1.0,1,16),&
       &0.0,0.0,0.0,0.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0], shape(OCURHT(1:16,7:8)))
  OCURHT(1:16,9:12) = reshape([real :: &
       &0.0,0.0,0.0,0.0,1.0,1.0,1.0,0.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,&
       &1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,spread(0.0,1,7),&
       &spread(0.0,1,16),&
       &spread(0.0,1,16)], shape(OCURHT(1:16,9:12)))

  !     OCURNF ZEROES OUT PROBABILITIES ON NATIONAL FORESTS BY SPECIES.
  OCURNF(1:20,1:2) = reshape([real :: &
       &0.,0.,0.,1.,1.,0.,1.,0.,0.,1.,spread(0.0,1,3),   1.,0.,1.,0.,0.,0.,0.,&
       &0.,0.,spread(1.0,1,3),   0.,1.,0.,1.,1.,spread(0.0,1,3),   1.,0.,1.,1.,0.,1.,0.], shape(OCURNF(1:20,1:2)))
  OCURNF(1:20,3:4) = reshape([real :: &
       &0.,0.,spread(1.0,1,3),   0.,1.,0.,spread(1.0,1,4),      0.,1.,0.,1.,1.,0.,1.,1.,&
       &0.,0.,spread(1.0,1,3),   0.,1.,0.,0.,1.,spread(0.0,1,3),   1.,0.,1.,1.,0.,1.,1.], shape(OCURNF(1:20,3:4)))
  OCURNF(1:20,5:6) = reshape([real :: &
       &spread(0.0,1,3),   1.,1.,0.,1.,spread(0.0,1,6),            1.,0.,1.,spread(0.0,1,4),&
       &spread(0.0,1,3),   1.,1.,0.,1.,spread(0.0,1,6),            1.,0.,1.,1.,spread(0.0,1,3)], shape(OCURNF(1:20,5:6)))
  OCURNF(1:20,7:8) = reshape([real :: &
       &0.,0.,spread(1.0,1,3),   0.,1.,0.,spread(1.0,1,4),      0.,1.,0.,1.,1.,0.,1.,1.,&
       &0.,0.,spread(1.0,1,3),   0.,1.,0.,spread(1.0,1,4),      0.,1.,0.,1.,1.,0.,1.,1.], shape(OCURNF(1:20,7:8)))
  OCURNF(1:20,9:12) = reshape([real :: &
       &0.,0.,spread(1.0,1,3),   0.,1.,0.,spread(1.0,1,4),      0.,1.,0.,1.,1.,0.,1.,1.,&
       &0.,0.,spread(1.0,1,3),0.,1.,0.,1.,spread(0.0,1,4),1.,0.,1.,1.,0.,1.,1.,&
       &spread(0.0,1,20),&
       &spread(0.0,1,20)], shape(OCURNF(1:20,9:12)))

  !     COMMON STATEMENT FOR PLOT VARIABLES.

  !     SPECIES LIST FOR KLAMATH MOUNTAINS VARIANT.

  !     1 = OTHER SOFTWOOD (OS)
  !     2 = SUGAR PINE (SP)                PINUS LAMBERTIANA
  !     3 = DOUGLAS-FIR (DF)               PSEUDOTSUGA MENZIESII
  !     4 = WHITE FIR (WF)                 ABIES CONCOLOR
  !     5 = MADRONE (MA)                   ARBUTUS MENZIESII
  !     6 = INCENSE CEDAR (IC)             CALOCEDRUS DECURRENS
  !     7 = CALIFORNIA BLACK OAK (BO)      QUERQUS KELLOGGII
  !     8 = TANOAK (TO)                    LITHOCARPUS DENSIFLORUS
  !     9 = RED FIR (RF)                   ABIES MAGNIFICA
  !    10 = PONDEROSA PINE (PP)            PINUS PONDEROSA
  !    11 = OTHER HARDWOOD (OH)
  !    12 = REDWOOD (RW)                   SEQUIOA SEMPERVIRENS

  JSP(1:MAXSP_TABLE) = [character(len=4) :: &
       &'OS ',   'SP ',   'DF ',   'WF ',   'MA ',   'IC ',   'BO ',&
       &'TO ',   'RF ',   'PP ',   'OH ',   'RW ']

  FIAJSP(1:MAXSP_TABLE) = [character(len=4) :: &
       &'299',   '117',   '202',   '015',   '361',   '081',   '818',&
       &'631',   '020',   '122',   '998',   '211']

  PLNJSP(1:MAXSP_TABLE) = [character(len=6) :: &
       &'2TN   ','PILA  ','PSME  ','ABCO  ','ARME  ','CADE27','QUKE  ',&
       &'LIDE3 ','ABMA  ','PIPO  ','2TB   ','SESE3 ']

  JTYPE = [integer :: 130,170,250,260,280,290,310,320,330,420,&
       &470,510,520,530,540,550,570,610,620,640,&
       &660,670,680,690,710,720,730,830,850,999,spread(0,1,92)]

  NSP(1:MAXSP_TABLE,:) = reshape([character(len=4) :: 'OS1','SP1','DF1','WF1','MA1','IC1','BO1','TO1','RF1',&
       &'PP1','OH1','RW1',&
       &'OS2','SP2','DF2','WF2','MA2','IC2','BO2','TO2','RF2',&
       &'PP2','OH2','RW2',&
       &'OS3','SP3','DF3','WF3','MA3','IC3','BO3','TO3','RF3',&
       &'PP3','OH3','RW3'], shape(NSP(1:MAXSP_TABLE,:)))

  !   COMMON STATEMENT FOR COEFFS VARIABLES

  HT1(1:MAXSP_TABLE) = [real :: &
       &4.78737,4.74961,4.78737,&
       &4.80268,4.73881,4.89619,&
       &4.80420,4.66181,4.83642,&
       &4.23251,4.66181,5.3401]
  HT2(1:MAXSP_TABLE) = [real :: &
       &-7.31698,-7.19103,-7.31698,-8.40657,-9.44913,&
       &-12.55873,-9.92422,-8.33117,-7.04795,-8.31711,&
       &-8.33117,-15.9354]

  !  RESIDUAL ERROR ESTIMATES MULTIPLIED BY 0.75 TO APPROXIMATE
  !  CORRECTION FOR MEASUREMENT ERROR:  6/11/91 WRW.

  SIGMAR(1:MAXSP_TABLE) = [real :: &
       !    & 0.4400 , 0.3617 , 0.4400 , 0.4400 , 0.4408 , 0.4684,
       !    & 0.4721 , 0.4744 , 0.4182 , 0.2606 , 0.4744 /
       &0.3300,  0.2713,  0.3300,  0.3300,  0.3306,  0.3513,&
       &0.3541,  0.3558,  0.3136,  0.1954,  0.3558,  0.6178]

  REGNBK = 2.999

  S0 = 55329D0
  SS = 55329.

  LSCRN = .false.
  JOSCRN = 6

  JOSUME = 13

  KOLIST = 27
  FSTOPEN = .false.

end subroutine BLKDAT_NC


!     SP07: RUN THIS VARIANT'S FORMER BLOCK DATA INITIALIZERS ONCE PER PROCESS.
!     THE CONSTRUCTOR IN BASE/BLKINIT.C CALLS THIS WHEN THE PROGRAM OR SHARED
!     LIBRARY IS LOADED, WHICH IS WHEN THE BLOCK DATA VALUES USED TO TAKE
!     EFFECT. NOTHING RESETS THEM PER STAND: SOME ARE CHANGED DURING A RUN
!     AND KEEP THEIR NEW VALUES, AS BEFORE.
!
!     EACH VARIANT DEFINES BLKINIT IN ITS OWN BLKDAT FILE WHILE THE 24
!     PROGRAMS ARE BUILT SEPARATELY. THE INITIALIZERS WRITE DISJOINT
!     STORAGE, AS THE BLOCK DATA UNITS DID, SO THEIR ORDER DOES NOT MATTER.
!
!     BINDIMPL_NC RUNS FIRST: IT BINDS THE VARIANT'S EQUATION AND FIRE
!     IMPLEMENTATIONS TO THEIR DISPATCHERS (MOD12 + SP10, SP11 + MOD14).

subroutine BLKINIT() bind(C, name='fvsBlockDataInit')
  use BINDIMPL_NC_MOD, only: BINDIMPL_NC
  use CUBRDS_NC_MOD, only: CUBRDS_NC
  use FMCBLK_NC_MOD, only: FMCBLK_NC
  use RDBLK1NC_MOD, only: RDBLK1_NC
  use ESBLKD_STRP_MOD, only: ESBLKD_STRP
  implicit none

  ! Check the native initializer without changing its external linkage.
  interface
    subroutine BLKDAT_NC()
    end subroutine BLKDAT_NC
  end interface

  logical, save :: LDONE = .false.

  if (LDONE) return
  LDONE = .true.
  call BINDIMPL_NC
  call BLKDAT_NC
  call CUBRDS_NC
  call FMCBLK_NC
  call RDBLK1_NC
  call ESBLKD_STRP
end subroutine BLKINIT