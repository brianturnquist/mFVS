!===============================!
!   Compute board foot volume   !
!===============================!
! WS $Id$
! WS implementation of LOGS (MOD12 + SP10), renamed LOGS_WS. The WS BINDIMPL
! routine binds it to the dispatcher in dispatch/logs_mod.f90 when the program
! is loaded; callers use the dispatcher. The bodies are unchanged.
module LOGS_WS_MOD
  use NATIVE_EXTENTS_MOD, only: MAXSP_TABLE => MAXSP_WS
  implicit none
  private
  public :: LOGS_WS

contains

  subroutine LOGS_WS(DBH,HT,IBCD,BDMIN,ISP,STMP,BV)
    implicit none

    !  REGION 5 BOARD FOOT VOLUME MODELS.
    !  TAPER EQUATIONS BY G.S.BIGING
    !  BY K.STUMPF, ADAPTED BY B.KRUMLAND, P.J.DAUGHERTY

    ! Common blocks
    include 'PRGPRM.f90'

    ! Variables
    integer :: IMAP(MAXSP)
    integer :: ISP,IBCD,JSP,N,NLOGS,IDU,ITEM,J
    real    :: XPS(6),TPCF1(6),TPCF2(6),BV,STMP,BDMIN,HT,DBH,TRIM,SLN,X,D
    real    :: SF(4,2),B2,B1,HI,DIBAHI,BVL,DTOP,Z1,HTM,S1,AH,DU,FRAC,TBV
    real    :: QTLN

    !     SPECIES LIST FOR WESTERN SIERRAS VARIANT.

    !     1 = SUGAR PINE (SP)                   PINUS LAMBERTIANA
    !     2 = DOUGLAS-FIR (DF)                  PSEUDOTSUGA MENZIESII
    !     3 = WHITE FIR (WF)                    ABIES CONCOLOR
    !     4 = GIANT SEQUOIA (GS)                SEQUOIADENDRON GIGANTEAUM
    !     5 = INCENSE CEDAR (IC)                LIBOCEDRUS DECURRENS
    !     6 = JEFFREY PINE (JP)                 PINUS JEFFREYI
    !     7 = CALIFORNIA RED FIR (RF)           ABIES MAGNIFICA
    !     8 = PONDEROSA PINE (PP)               PINUS PONDEROSA
    !     9 = LODGEPOLE PINE (LP)               PINUS CONTORTA
    !    10 = WHITEBARK PINE (WB)               PINUS ALBICAULIS
    !    11 = WESTERN WHITE PINE (WP)           PINUS MONTICOLA
    !    12 = SINGLELEAF PINYON (PM)            PINUS MONOPHYLLA
    !    13 = PACIFIC SILVER FIR (SF)           ABIES AMABILIS
    !    14 = KNOBCONE PINE (KP)                PINUS ATTENUATA
    !    15 = FOXTAIL PINE (FP)                 PINUS BALFOURIANA
    !    16 = COULTER PINE (CP)                 PINUS COULTERI
    !    17 = LIMBER PINE (LM)                  PINUS FLEXILIS
    !    18 = MONTEREY PINE (MP)                PINUS RADIATA
    !    19 = GRAY PINE (GP)                    PINUS SABINIANA
    !         (OR CALIFORNIA FOOTHILL PINE)
    !    20 = WASHOE PINE (WE)                  PINUS WASHOENSIS
    !    21 = GREAT BASIN BRISTLECONE PINE (GB) PINUS LONGAEVA
    !    22 = BIGCONE DOUGLAS-FIR (BD)          PSEUDOTSUGA MACROCARPA
    !    23 = REDWOOD (RW)                      SEQUOIA SEMPERVIRENS
    !    24 = MOUNTAIN HEMLOCK (MH)             TSUGA MERTENSIANA
    !    25 = WESTERN JUNIPER (WJ)              JUNIPERUS OCIDENTALIS
    !    26 = UTAH JUNIPER (UJ)                 JUNIPERUS OSTEOSPERMA
    !    27 = CALIFORNIA JUNIPER (CJ)           JUNIPERUS CALIFORNICA
    !    28 = CALIFORNIA LIVE OAK (LO)          QUERCUS AGRIFOLIA
    !    29 = CANYON LIVE OAK (CY)              QUERCUS CHRYSOLEPSIS
    !    30 = BLUE OAK (BL)                     QUERCUS DOUGLASII
    !    31 = CALIFORNIA BLACK OAK (BO)         QUERQUS KELLOGGII
    !    32 = VALLEY OAK (VO)                   QUERCUS LOBATA
    !         (OR CALIFORNIA WHITE OAK)
    !    33 = INTERIOR LIVE OAK (IO)            QUERCUS WISLIZENI
    !    34 = TANOAK (TO)                       LITHOCARPUS DENSIFLORUS
    !    35 = GIANT CHINQUAPIN (GC)             CHRYSOLEPIS CHRYSOPHYLLA
    !    36 = QUAKING ASPEN (AS)                POPULUS TREMULOIDES
    !    37 = CALIFORNIA-LAUREL (CL)            UMBELLULARIA CALIFORNICA
    !    38 = PACIFIC MADRONE (MA)              ARBUTUS MENZIESII
    !    39 = PACIFIC DOGWOOD (DG)              CORNUS NUTTALLII
    !    40 = BIGLEAF MAPLE (BM)                ACER MACROPHYLLUM
    !    41 = CURLLEAF MOUNTAIN-MAHOGANY (MC)   CERCOCARPUS LEDIFOLIUS
    !    42 = OTHER SOFTWOODS (OS)
    !    43 = OTHER HARDWOODS (OH)

    !  SURROGATE EQUATION ASSIGNMENT:

    !    FROM EXISTING WS EQUATIONS --
    !      USE 1(SP) FOR 11(WP) AND 24(MH)
    !      USE 2(DF) FOR 22(BD)
    !      USE 3(WF) FOR 13(SF)
    !      USE 4(GS) FOR 23(RW)
    !      USE 8(PP) FOR 18(MP)
    !      USE 34(TO) FOR 35(GC), 36(AS), 37(CL), 38(MA), AND 39(DG)
    !      USE 31(BO) FOR 28(LO), 29(CY), 30(BL), 32(VO), 33(IO), 40(BM), AND
    !                     43(OH)

    !    FROM CA VARIANT --
    !      USE CA11(KP) FOR 12(PM), 14(KP), 15(FP), 16(CP), 17(LM), 19(GP), 20(WE),
    !                       25(WJ), 26(WJ), AND 27(CJ)
    !      USE CA12(LP) FOR 9(LP) AND 10(WB)

    !    FROM SO VARIANT --
    !      USE SO30(MC) FOR 41(MC)

    !    FROM UT VARIANT --
    !      USE UT17(GB) FOR 21(GB)

    !  DATA STATEMENTS

    data TPCF1/&
         &1.01959, 1.06932, 1.07134, 1.02929, 1.09262, 1.07588/

    data TPCF2/&
         &0.33567, 0.41563, 0.47216, 0.33401, 0.36530, 0.35378/

    data XPS/&
         &0.95204, 0.92368, 0.89659, 0.95411, 0.94976, 0.95222/

    data IMAP(1:MAXSP_TABLE)/&
         &2,  4,  5,  1,  3,  1,  6,  1,  1,  1,&
         &2,  1,  5,  1,  1,  1,  1,  1,  1,  1,&
         &1,  4,  1,  2,  1,  1,  1,  1,  1,  1,&
         &1,  1,  1,  3,  3,  3,  3,  3,  3,  1,&
         &3,  1,  1/

    !  DEFINE NOMINAL SCALING STANDARDS: SLN=STANDARD LOG LENGTH;
    !  TRIM=KERF.

    data SLN,TRIM/16.3,0.3/

    !  SCRIBNER VOL. FACTORS FOR SMALL LOGS

    data SF/1.249,1.608,1.854,2.410,1.160,1.400,1.501,2.084/

    !  STATEMENT FUNCTION TO CALC. DIB AT H(I)

    DIBAHI(HI,HT,B1,B2,D,X) = D*(B1+B2*ALOG(1.-X*(HI/HT)**(1./3.)))

    ! Initialize the volume estimate
    BV = 0.0

    !   VOLUMES FOR SOME SPECIES ARE CALCULATED FROM FORMULA.

    select case (ISP)
    case(4)

       !       GIANT SEQUOIA FROM WENSEL AND SCHOENHEIDE

       BVL = -5.66831 + 2.21035*ALOG(DBH) + 0.91921*ALOG(HT)
       BV = EXP(BVL)

    case(28:33,40,43)

       !       BLACK OAK EQ FROM PNW 414
       !       EQN IS IN CUBIC FEET, APPLY BF/CF RATIO   R.JOHNSON

       BV = .00124 * DBH**2.68 * HT**0.424
       BV = BV * 5.0

    case default

       !  VOLUME FOR OTHER SPECIES IS COMPUTED FROM LOG RULE.  JSP MAPS
       !  SPECIES ONTO A TAPER MODEL.

       JSP = IMAP(ISP)
       DTOP = IBCD

       !  CHECK FOR MERCHANTABILITY LIMITS.

       if (DBH.le.DTOP .or. DBH.lt.BDMIN) go to 100
       Z1 = EXP((DTOP/DBH - TPCF1(JSP))/TPCF2(JSP)) - 1.

       !  HTM IS TOTAL MERCHANTABLE LENGTH ADJUSTED FOR STUMP HEIGHT.
       !  RETURN IF LESS THAN 1/2 LOG.

       HTM = (Z1/(-XPS(JSP)))**3*HT - STMP
       if (HTM.le.(.5*SLN)) go to 100

       !  NLOGS IS THE TOTAL NUMBER OF LOGS EXCLUDING THE TOP FULL LOG AND ANY
       !  PARTIAL LOG ABOVE IT.

       NLOGS = INT(HTM/SLN -1.)
       if (NLOGS.le.0) go to 80
       S1 = SLN
       AH = 0.0
       BV = 0.0
       N = 0
       IDU = 0
       ITEM = 1
       60 continue
       do J = 1,NLOGS
          HI = FLOAT(J)*S1+AH
          DU = DIBAHI(HI,HT,TPCF1(JSP),TPCF2(JSP),DBH,XPS(JSP))
          FRAC = ((S1-TRIM)/16.0)
          if (DU.le.9.0) then
             IDU = INT(DU +.5 -5.)
             if (IDU.le.0) IDU = 1
             N = 1
             if (S1.lt.SLN)N = 2
             TBV = SF(IDU,N) * S1
          else
             TBV = ((.79*DU -2.0)*DU -4.)*FRAC
          end if
          TBV = INT(TBV/10. + .5) * 10.
          BV = BV+TBV
          70 continue
       end do
       if (ITEM.eq.2) go to 100

       !  RETURN TO STATEMENT 60 TO COMPUTE VOLUME FOR TOP LOGS.

       80 ITEM = 2
       AH = NLOGS*SLN
       if (AH.le.0)AH = 0.0
       QTLN = HTM-AH
       NLOGS = 2
       if (QTLN.lt.(1.5*SLN))NLOGS = 1
       S1 = QTLN/FLOAT(NLOGS)
       go to 60
       100 continue
    end select

    return
  end subroutine LOGS_WS

end module LOGS_WS_MOD
