!===============================================!
!   Compute board foot volume from a log rule   !
!===============================================!
! Each variant maps its species to a taper model or to a volume formula. CA, CR,
! OC, OP, PN and WC use taper model 1 for every species without a formula. EM
! and NC have separate LOGS routines.
!
! Upstream provenance (USDAForestService/ForestVegetationSimulator).
! Last reconciled upstream commit: 5d725206 (MRG04d).
!   LOGS_AK  ak/logs.f  AK
!   LOGS_KT  kt/logs.f  KT
!   LOGS_UT  ut/logs.f  UT
!   LOGS_VBASE  vbase/logs.f  CA, CI, CR, IE, NE, OC, OP, PN, SO, WC
!   LOGS_WS  ws/logs.f  WS
module LOGS_FAMILY_MOD
  use VARCFG_MOD, only: CFG_VARIANTCD
  use NATIVE_EXTENTS_MOD, only: MAXSP_AK, MAXSP_NE, MAXSP_UT, MAXSP_WS
  implicit none
  private
  public :: LOGS_FAMILY

  ! Species with a volume formula instead of a taper model.
  integer, parameter :: SEQUOIA = 7, OAK = 8

  !  1=SF  2=AF  3=YC  4=TA  5=WS  6=LS  7=BE  8=SS  9=LP 10=RC 11=WH 12=MH
  ! 13=OS 14=AD 15=RA 16=PB 17=AB 18=BA 19=AS 20=CW 21=WI 22=SU 23=OH
  integer, parameter :: IMAP_AK(MAXSP_AK) = [&
       &4, 6, 3, 1, 1, 1, 1, 1, OAK, 2, SEQUOIA, 5,&
       &3, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1]

  ! CI, IE, KT and SO share these mappings. Their other species use model 3.
  integer, parameter :: IMAP_IE(11) = [1, 2, 4, 5, SEQUOIA, 3, OAK, 1, 6, 1, 3]

  integer, parameter :: IMAP_NE(MAXSP_NE) = [1, 2, 4, 5, SEQUOIA, 5, OAK, 1, 3, 1, 1,&
       &6, 6, 6, 6, 1, 1, 3, 3, 3, 3, 3, 3, 3, 3, spread(1,1,MAXSP_NE-25)]

  !  1=WB  2=LM  3=DF  4=WF  5=BS  6=AS  7=LP  8=ES  9=AF 10=PP 11=PI 12=WJ
  ! 13=GO 14=PM 15=RM 16=UJ 17=GB 18=NC 19=FC 20=MC 21=BI 22=BE 23=OS 24=OH
  integer, parameter :: IMAP_UT(MAXSP_UT) = [&
       &1, 2, 4, 5, 1, 3, 1, 1, 6, 1,&
       &1, 1, 1, 1, 1, 1, 1, 1, 1, 3,&
       &3, 1, 3, 1]

  !  1=SP  2=DF  3=WF  4=GS  5=IC  6=JP  7=RF  8=PP  9=LP 10=WB 11=WP 12=PM
  ! 13=SF 14=KP 15=FP 16=CP 17=LM 18=MP 19=GP 20=WE 21=GB 22=BD 23=RW 24=MH
  ! 25=WJ 26=UJ 27=CJ 28=LO 29=CY 30=BL 31=BO 32=VO 33=IO 34=TO 35=GC 36=AS
  ! 37=CL 38=MA 39=DG 40=BM 41=MC 42=OS 43=OH
  integer, parameter :: IMAP_WS(MAXSP_WS) = [&
       &2, 4, 5, SEQUOIA, 3, 1, 6, 1, 1, 1,&
       &2, 1, 5, 1, 1, 1, 1, 1, 1, 1,&
       &1, 4, 1, 2, 1, 1, 1, OAK, OAK, OAK,&
       &OAK, OAK, OAK, 3, 3, 3, 3, 3, 3, OAK,&
       &3, 1, OAK]

contains

  subroutine LOGS_FAMILY(DBH,HT,IBCD,BDMIN,ISP,STMP,BV)
    implicit none

    !  REGION 5 BOARD FOOT VOLUME MODELS.
    !  TAPER EQUATIONS BY G.S.BIGING
    !  BY K.STUMPF, ADAPTED BY B.KRUMLAND, P.J.DAUGHERTY

    ! Common blocks
    include 'PRGPRM.f90'

    ! Variables
    real    :: XPS(6),TPCF1(6),TPCF2(6)
    real    :: SF(4,2)
    real    :: BV,STMP,BDMIN,HT,DBH,TRIM,SLN,X,D,B2,B1
    real    :: DIBAHI,BVL,DTOP,Z1,HTM,S1,AH,HI,DU,FRAC,TBV,QTLN
    integer :: ISP,IBCD,JSP,NLOGS,N,IDU,ITEM,J

    data TPCF1/&
         &1.01959, 1.06932, 1.07134, 1.02929, 1.09262, 1.07588/
    data TPCF2/&
         &0.33567, 0.41563, 0.47216, 0.33401, 0.36530, 0.35378/
    data XPS/&
         &0.95204, 0.92368, 0.89659, 0.95411, 0.94976, 0.95222/

    !  DEFINE NOMINAL SCALING STANDARDS: SLN=STANDARD LOG LENGTH;
    !  TRIM=KERF.

    data SLN,TRIM/16.3,0.3/

    !  SCRIBNER VOL. FACTORS FOR SMALL LOGS

    data SF/1.249,1.608,1.854,2.410,1.160,1.400,1.501,2.084/

    !  STATEMENT FUNCTION TO CALC. DIB AT H(I)

    DIBAHI(HI,HT,B1,B2,D,X) = D*(B1+B2*ALOG(1.-X*(HI/HT)**(1./3.)))

    ! Initialize the volume estimate
    BV = 0.0

    !  JSP MAPS SPECIES ONTO A TAPER MODEL OR A FORMULA.

    select case (CFG_VARIANTCD)
    case ('AK')
       JSP = IMAP_AK(ISP)
    case ('NE')
       JSP = IMAP_NE(ISP)
    case ('UT')
       JSP = IMAP_UT(ISP)
    case ('WS')
       JSP = IMAP_WS(ISP)
    case ('CA','CR','OC','OP','PN','WC')
       JSP = 1
       if (ISP.eq.5) JSP = SEQUOIA
       if (ISP.eq.7) JSP = OAK
    case default
       JSP = 3
       if (ISP.le.11) JSP = IMAP_IE(ISP)
    end select

    if (JSP.eq.SEQUOIA) then

       !       GIANT SEQUOIA FROM WENSEL AND SCHOENHEIDE

       BVL = -5.66831 + 2.21035*ALOG(DBH) + 0.91921*ALOG(HT)
       BV = EXP(BVL)
       return
    end if
    if (JSP.eq.OAK) then

       !       BLACK OAK EQ FROM PNW 414
       !       EQN IS IN CUBIC FEET, APPLY BF/CF RATIO   R.JOHNSON

       BV = .00124 * DBH**2.68 * HT**0.424
       BV = BV * 5.0
       return
    end if

    !  VOLUME FOR OTHER SPECIES IS COMPUTED FROM LOG RULE.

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
          IDU = INT(DU+.5 -5.)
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
    return
  end subroutine LOGS_FAMILY

end module LOGS_FAMILY_MOD
