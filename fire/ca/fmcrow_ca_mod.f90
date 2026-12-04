!======================!
!   fire/ca : fmcrow   !
!======================!
! FIRE-CA $Id$
! CA, OC implementation of FMCROW (SP11 + MOD14), renamed FMCROW_CA. Each of
! these variants' BINDIMPL routine binds it to the dispatcher in
! dispatch/fmcrow_mod.f90 when the program is loaded; callers use the
! dispatcher. The bodies are unchanged.
module FMCROW_CA_MOD
  use NATIVE_EXTENTS_MOD, only: MAXSP_TABLE => MAXSP_CA
  implicit none
  private
  public :: FMCROW_CA

contains

  subroutine FMCROW_CA
    use PCTILE_MOD, only: PCTILE
    use RDPSRT_MOD, only: RDPSRT
    use FMCROWW_MOD, only: FMCROWW
    use FMCROWE_MOD, only: FMCROWE
    use DBCHK_MOD, only: DBCHK
    use FMCOM_MOD, only: CROWNW, GROW, V2T
    use ARRAYS_MOD, only: DBH, HT, ICR, ISP, ITRUNC, PROB
    use CONTRL_MOD, only: ICYC, ITRN, JOSTND
    implicit none

    !     CALLED FROM: FMSDIT, FMPRUN
    !     CALLS        RDPSRT
    !                  PCTILE
    !  Purpose:
    !     This subroutine calculates CROWNW(tree,size), the weight of
    !     various sizes of crown material that is associated with each tree
    !     record in the current stand.  These weights depend on tree
    !     species, diameter, height, and crown ratio according to the
    !     relationships described in Brown & Johnston, 1976, 'Debris
    !     Prediction System', Fuel Science RWU 2104, which is itself
    !     based primarily on Res Paper INT-197.

    !     NOTE:  The allocation between crown size class 4 and 5 is
    !            somewhat arbitrary, with class 5 currently not receiving any.

    !  Local variable definitions:

    !     D;        Dbh
    !     H:        Height
    !     HPCT:     Height PerCenTile ranking of each tree list element
    !     HPOINT:   Height POINTer: specifies which tree list element has
    !               the tallest trees, next tallest, and so on.
    !     IC:       length of live Crown
    !     SP:       SPecies

    !  Common block variables and parameters:

    !.... Parameter include files.
    ! Common blocks
    include 'PRGPRM.f90'
    include 'FMPARM.f90'

    !.... Common include files.

    !.... Parameter statements.

    ! Variables
    logical :: DEBUG
    integer :: I,J,IC,ISPMAP(MAXSP),HPOINT(MAXTRE)
    integer :: ITR,SPIW,SPIE
    real    :: D,H,HPCT(MAXTRE),HP,SG,JUNK,XV(0:5)

    !     INDEX TO THE CROWN EQUATIONS USED BY THE WESTERN (FMCROWW) AND
    !     EASTERN (FMCROWE) CROWN EQUATION ROUTINES. EASTERN EQUATIONS ARE
    !     BASED ON LS-FFE; WESTERN ON CR-FFE (BUT ARE NEARLY UNIFORM ACROSS
    !     ALL WESTERN FFE VARIANTS). IN THE TABLE BELOW, A '-' IN THE
    !     "MAPS TO" COLUMN INDICATES A SPECIES THAT MAPS TO ITSELF

    !     I   NAME                     MAPS TO          WEST   EAST

    !     1 = PORT ORFORD CEDAR        western redcedar  7
    !     2 = INCENSE CEDAR            -                20
    !     3 = WESTERN REDCEDAR         -                 7
    !     4 = WHITE FIR                grand fir         4
    !     5 = CALIFORNIA RED FIR       grand fir         4
    !     6 = SHASTA RED FIR           grand fir         4
    !     7 = DOUGLAS-FIR              -                 3
    !     8 = WESTERN HEMLOCK          -                 6
    !     9 = MOUNTAIN HEMLOCK         -                24
    !    10 = WHITEBARK PINE           -                14
    !    11 = KNOBCONE PINE            lodgepole pine   11
    !    12 = LODGEPOLE PINE           -                11
    !    13 = COULTER PINE             lodgepole pine   11
    !    14 = LIMBER PINE              lodgepole pine   11
    !    15 = JEFFREY PINE             w white pine     15
    !    16 = SUGAR PINE               w white pine     15
    !    17 = WESTERN WHITE PINE       -                15
    !    18 = PONDEROSA PINE           -                13
    !    19 = MONTEREY PINE            ponderosa pine   13
    !    20 = GRAY PINE                lodgepole pine   11
    !    21 = WESTERN JUNIPER          R.M. juniper     16
    !    22 = BREWER SPRUCE            Engelmann spruce 18
    !    23 = GIANT SEQUOIA            -                19
    !    24 = PACIFIC YEW              western redcedar  7
    !    25 = OTHER SOFTWOODS          ponderosa pine   13
    !    26 = COAST LIVE OAK           tanoak           17
    !    27 = CANYON LIVE OAK          tanoak           17
    !    28 = BLUE OAK                 Cal black oak    21
    !    29 = ENGELMANN OAK            tanoak           17
    !    30 = OREGON WHITE OAK         Cal black oak    21
    !    31 = CALIFORNIA BLACK OAK     -                21
    !    32 = VALLEY WHITE OAK         Cal black oak    21
    !    33 = INTERIOR LIVE OAK        tanoak           17
    !    34 = BIGLEAF MAPLE            -                 5
    !    35 = CALIFORNIA BUCKEYE       comm. hardwoods          44
    !    36 = RED ALDER                -                23
    !    37 = PACIFIC MADRONE          -                10
    !    38 = GOLDEN CHINKAPIN         tanoak           17
    !    39 = PACIFIC DOGWOOD          flowering dogwood        56
    !    40 = OREGON ASH               white ash                29
    !    41 = WALNUT                   black walnut             46
    !    42 = TANOAK                   -                17
    !    43 = CALIFORNIA SYCAMORE      sycamore                 60
    !    44 = QUAKING ASPEN            -                        41
    !    45 = BLACK COTTONWOOD         eastern cottonwood       17
    !    46 = WILLOW                   willow sp                64
    !    47 = CALIFORNIA NUTMEG        tanoak           17
    !    48 = CALIFORNIA LAUREL        tanoak           17
    !    49 = OTHER HARDWOODS          Cal black oak    21
    !    50 = COAST REDWOOD            -                19
    data ISPMAP(1:MAXSP_TABLE) / 7,20, 7, 4, 4, 4, 3, 6,24,14,&
         &11,11,11,11,15,15,15,13,13,11,&
         &16,18,19, 7,11,17,17,21,17,21,&
         &21,21,17, 5,44,23,10,17,56,29,&
         &46,17,60,41,17,64,17,17,21,19/

    !     CHECK FOR DEBUG

    call DBCHK (DEBUG,'FMCROW',6,ICYC)
    if (DEBUG) write(JOSTND,7) ICYC,ITRN
    7 format(' ENTERING FMCROW CYCLE = ',I2,' ITRN=',I5)

    if (ITRN.eq.0) return

    !     YOU'LL NEED TO KNOW PERCENTILE HEIGHT OF EACH TREE.
    !     TO GET THIS, MAKE AN ARRAY THAT LISTS THE TREE LIST ELEMENTS
    !     IN DESCENDING ORDER BY THE HEIGHT OF EACH RECORD:

    call RDPSRT(ITRN,HT,HPOINT,.true.)

    !     NOW CALL PCTILE TO GET THE HEIGHT PERCENTILE OF EACH RECORD.
    !     NOTE THAT PCTILE ONLY WORKS IF YOU PASS IT THE DENSITY OF TREES IN
    !     EACH RECORD RATHER THAN THE HEIGHT OF THE RECORD. NOTE ALSO THAT
    !     ANY RECORDS WITH NO TREES WILL NONETHELESS COME BACK WITH THE
    !     PERCENTILE RANKING IMPLIED BY THEIR HEIGHT. SUCH RECORDS WILL NOT
    !     INFLUENCE THE PERCENTILE RANKING OF TREES IN OTHER RECORDS.

    call PCTILE (ITRN, HPOINT, PROB, HPCT, JUNK)

    do I = 1,ITRN

       !       INCREMENT GROW TO KEEP TRACK OF WHETHER THIS CROWN IS FREE
       !       TO GROW AFTER BEING BURNED IN A FIRE.  SKIP THE REST OF THE LOOP
       !       IF GROW IS STILL LESS THAN 1 AFTER THE INCREMENT.

       if (GROW(I) .lt.1) GROW(I) = GROW(I) + 1
       if (GROW(I) .lt.1) goto 999

       !       ARGUMENTS TO PASS

       SPIW = ISP(I)
       SPIE = ISPMAP(SPIW)

       D = DBH(I)
       H = HT(I)
       IC = ICR(I)
       ITR = ITRUNC(I)
       HP = HPCT(I)
       SG = V2T(SPIW)

       !       INITIALIZE ALL THE CANOPY COMPONENTS TO ZERO, AND SKIP THE REST
       !       OF THIS LOOP IF THE TREE HAS NO DIAMETER, HEIGHT, OR LIVE CROWN.

       do J = 0,5
          XV(J) = 0.0
       end do

       select case (SPIW)
       case (35,39,40,41,43,44,45,46)
          call FMCROWE(SPIE,SPIW,D,H,IC,SG,XV)
       case default
          call FMCROWW(SPIE,D,H,ITR,IC,HP,SG,XV)
       end select

       !       COPY TEMPORARY VALUES TO FFE ARRAY

       do J = 0,5
          CROWNW(I,J) = XV(J)
          if (DEBUG) write(JOSTND,*) 'I=',I,' size=',J,&
               &' CROWNW=',CROWNW(I,J)
       end do

       999 continue
    end do

    return
  end subroutine FMCROW_CA

end module FMCROW_CA_MOD
