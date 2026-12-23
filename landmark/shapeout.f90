!-----------------------------------------------------------------------------
!
! SHAPEOUT
!
! The program writes a *.SHP file using structured data 
! developed in the program
!
!-----------------------------------------------------------------------------

subroutine shapeout

use pnt_net
use ShapeFile
use DBF
use GestoreCampi

implicit none

integer (kind=ISP) :: cnt_el, cnt_pnt, n_pnt, i, j, cnt_jun, cnt_el_pruned
integer (kind=ISP) :: n_pnt_A_th, pnt_A_th, curr_pnt
integer (kind=ISP) :: i_last, i_slast, i_passo, i_passo_dtm
integer (kind=ISP) :: j_last, j_slast, j_passo, j_passo_dtm
integer (kind=ISP) :: i_last_dtm, i_slast_dtm
integer (kind=ISP) :: j_last_dtm, j_slast_dtm
integer (kind=ISP) :: ir, ic, passo_mem, set, cnt_pp
real (kind=RSP) :: A_last, A_spread

character(len=512):: nomeSHP

type(PolyLine)::pp
type(DBFfile)::db

call cpu_time(start_time)


select case (ffss)
!---------------------------------------------------------------------
case (1)  ! THALWEG POINTS
! if drpt_save == 1_ISP only thalweg_pnt.bin is saved
! if drpt_save == 2_ISP thalweg_pnt.bin and thalweg_pnt.shp are saved
! if drpt_save == 3_ISP only thalweg_pnt.shp is saved
if (drpt_save >= 0_ISP) then

if (drpt_save == 1_ISP) then 
   write(6,*) 'writing file thalweg_pnt.shp'
end if 

if (drpt_save == 2_ISP) then 
   write(6,*) 'writing file thalweg_pnt.bin'
   open(2239,file='thalweg_pnt.bin',access='stream',status='replace',form='unformatted')
   write(2239) n_drpt
end if

if (drpt_save == 3_ISP) then 
   write(6,*) 'writing file thalweg_pnt.shp and thalweg_pnt.bin'
   open(2239,file='thalweg_pnt.bin',access='stream',status='replace',form='unformatted')
   write(2239) n_drpt
end if 

if (drpt_save == 1_ISP .or. drpt_save == 3_ISP) then 
   nomeSHP='thalweg_pnt'

   call IniziaScrittura(nomeSHP,1) ! 1 Points

   call ResetCampi()
   call SetCampo('id_pnt','N',10,0)
   call SetCampo('i','N',10,0)
   call SetCampo('j','N',10,0)
   call SetCampo('Z','F',15,2)
   call SetCampo('fldir','N',10,0)
   call SetCampo('fldir_ss','N',10,0)
   call SetCampo('A_inflow','F',15,2)
   call SetCampo('upl','F',15,2)
   call SetCampo('dpl','F',15,2)
   call SetCampo('id_ch','N',10,0)
   call SetCampo('id_endo','N',10,0)

   if (.not. CreaFileDb(trim(nomeSHP)//".DBF") ) STOP "Fallito creadb"

   call InitDbf(TRIM(nomeSHP)//".DBF", db, ConsentiScrittura= .TRUE.)
end if 

cnt_perc=10_ISP


do cnt_el=1,n_drpt
    i=dr_pt(cnt_el)%i
    j=dr_pt(cnt_el)%j

  ! if (drpt_save == 2_ISP .or. drpt_save == 3_ISP) then 
  if (drpt_save == 1_ISP .or. drpt_save == 3_ISP) then 
    allocate(pp%Points(1))     
    pp%Points(1)%x=xllcorner+(j*delta_x)-delta_x/2
    pp%Points(1)%y=yllcorner+((N-i)*delta_y)+delta_y/2
    pp%ShapeType=1
    pp%numPoints=1
    call ScriviPolyline(pp)
    call Add_Record(db) 
    call Set_Field(db,'id_pnt',dr_pt(cnt_el)%id_pnt)
    call Set_Field(db,'i',dr_pt(cnt_el)%i) 
    call Set_Field(db,'j',dr_pt(cnt_el)%j) 
    call Set_Field(db,'Z',dr_pt(cnt_el)%Z)               
    if (associated(dr_pt(cnt_el)%fldir)) then
       call Set_Field(db,'fldir',dr_pt(cnt_el)%fldir)  
    else
        call Set_Field(db,'fldir',0_ISP)
    end if
    if (associated(dr_pt(cnt_el)%fldir_ss)) then
        call Set_Field(db,'fldir_ss',dr_pt(cnt_el)%fldir_ss)
    else
        call Set_Field(db,'fldir_ss',0_ISP)
    end if
    call Set_Field(db,'A_inflow',dr_pt(cnt_el)%A_in)
    call Set_Field(db,'upl',dr_pt(cnt_el)%upl) 
    call Set_Field(db,'dpl',dr_pt(cnt_el)%dpl) 
    if (associated(dr_pt(cnt_el)%id_ch)) then
       call Set_Field(db,'id_ch',dr_pt(cnt_el)%id_ch) 
    else
       call Set_Field(db,'id_ch',0_ISP) 
    end if
    call Set_Field(db,'id_endo',-1_ISP*dr_pt(cnt_el)%id_endo) 
    call Scrivi_Record(db)
    deallocate(pp%Points)
  end if
 
  ! if (drpt_save == 1_ISP .or. drpt_save == 2_ISP) then
  if (drpt_save == 2_ISP .or. drpt_save == 3_ISP) then  
      write(2239) dr_pt(cnt_el)%id_pnt
      write(2239) dr_pt(cnt_el)%i             
      write(2239) dr_pt(cnt_el)%j     
      write(2239) dr_pt(cnt_el)%Z
      if (associated(dr_pt(cnt_el)%fldir)) then
         write(2239) dr_pt(cnt_el)%fldir
      else
         write(2239) 0_ISP
      end if
      if (associated(dr_pt(cnt_el)%fldir_ss)) then
         write(2239) dr_pt(cnt_el)%fldir_ss
      else
         write(2239) 0_ISP
      end if
      write(2239) dr_pt(cnt_el)%A_in
      write(2239) dr_pt(cnt_el)%upl
      write(2239) dr_pt(cnt_el)%dpl
      if (associated(dr_pt(cnt_el)%id_ch)) then
         write(2239) dr_pt(cnt_el)%id_ch
      else
         write(2239) 0_ISP
      end if     
      write(2239) dr_pt_in(cnt_el)%ninf    
      if (dr_pt_in(cnt_el)%ninf > 0_ISP) then
         write(2239) dr_pt_in(cnt_el)%inflow(1:dr_pt_in(cnt_el)%ninf)
      end if    
  end if


   perc=real(cnt_el)/real(n_drpt)
   if (floor(perc*100) >= cnt_perc) then
      write(6,'(a,i6,a)') ''//achar(27)//'[38;2;253;252;187m ',int(cnt_perc),'% completed'//achar(27)//'[0m'
      cnt_perc=cnt_perc+step       
   end if

end do

! if (drpt_save == 2_ISP .or. drpt_save == 3_ISP) then
if (drpt_save == 1_ISP .or. drpt_save == 3_ISP) then 
   call ChiudiScrittura()
   call CloseDBf(db) 
end if

! if (drpt_save == 1_ISP .or. drpt_save == 2_ISP) then
if (drpt_save == 2_ISP .or. drpt_save == 3_ISP) then 
   close (2239)
end if

end if

!---------------------------------------------------------------------
case (2)  ! THALWEG NETWORK
! if drnet_save == 1_ISP only thalweg_net.bin is saved
! if drnet_save == 2_ISP thalweg_net.bin and thalweg_net.shp are saved
! if drnet_save == 3_ISP only thalweg_net.shp is saved
! if drnet_save == 4_ISP thalweg_net.bin, thalweg_net.shp and thalweg_net_se.shp is saved
if (drnet_save >= 0_ISP) then

if (drnet_save == 1_ISP) then 
   write(6,*) 'writing file thalweg_net.shp'
end if

if (drnet_save == 2_ISP) then 
   write(6,*) 'writing file thalweg_net.bin'
   open(2239,file='thalweg_net.bin',access='stream',status='replace',form='unformatted')   
   write(2239) n_drnet
end if

if (drnet_save == 3_ISP .or. drnet_save == 4_ISP) then 
   write(6,*) 'writing file thalweg_net.shp and thalweg_net.bin'
   open(2239,file='thalweg_net.bin',access='stream',status='replace',form='unformatted')   
   write(2239) n_drnet 
end if 

! if (drnet_save == 2_ISP .or. drnet_save == 3_ISP) then 
if (drnet_save == 1_ISP .or. drnet_save >= 3_ISP) then 
! if (drnet_save >= 2_ISP) then      ! aggiunto 07/07/2025 al posto della linea sopra
   nomeSHP='thalweg_net'

   call IniziaScrittura(nomeSHP,3) ! 3 Polyline

   call ResetCampi()
   call SetCampo('id_ch','N',10,0)
   call SetCampo('id_start','N',10,0)
   call SetCampo('id_end','N',10,0)
   call SetCampo('length','F',15,2)
   call SetCampo('id_ch_out','N',10,0)
   ! call SetCampo('flag_tmp','N',10,0)
   call SetCampo('id_ch_main','N',10,0)
   ! call SetCampo('nc_out_ci','N',20,0)
   call SetCampo('A_out','F',15,2)
   call SetCampo('hso','N',10,0)
   call SetCampo('n_jun','N',10,0)
   ! call SetCampo('id_endo','N',10,0)

   if (.not. CreaFileDb(trim(nomeSHP)//".DBF") ) STOP "Fallito creadb"

   call InitDbf(TRIM(nomeSHP)//".DBF", db, ConsentiScrittura= .TRUE.)
end if

cnt_perc=10_ISP

do cnt_el=1,n_drnet
    
    ! Per le simulazioni
    if (dr_net(cnt_el)%hso >= hso_th) then ! 
    ! if (dr_net(cnt_el)%length >= length_th) then  ! sostituita da quella sopra il 30/06/22
    

        !WRITE(6,*) 'cnt_el',cnt_el

    n_pnt=dr_net(cnt_el)%nel
    
    if (ncell_th > 0) then
       n_pnt_A_th=0_ISP
       do cnt_pnt=1,n_pnt
          if (dr_pt( dr_net(cnt_el)%id_pnts(cnt_pnt)%id_pnt )%A_in+1_ISP >= ncell_th) then
             n_pnt_A_th=n_pnt_A_th+1_ISP  ! numero di punti dell'elemento corrrente che hanno area di monte maggiore della soglia imposta per il pruning
          end if     
       end do
    else
        n_pnt_A_th=n_pnt
    end if
    
   cnt_el_pruned=0    !  09/01/2025

    if (n_pnt_A_th > 1_ISP) then

    cnt_el_pruned=cnt_el_pruned+1  ! 09/01/2025

   ! TMP DA CANC
        ! i=dr_pt(dr_net(cnt_el)%id_pnts(1)%id_pnt)%i
        ! j=dr_pt(dr_net(cnt_el)%id_pnts(1)%id_pnt)%j
        ! IF (i >= 0 .and. i <= 20) then
        ! IF (j >= 3780 .and. j <= 4500) then
    ! FINE TMP DA CANC

    ! next to rows Added v3.3.5    
    ! To modify le id_start according to the pruning
    curr_pnt=n_pnt-n_pnt_A_th+1_ISP
    dr_net(cnt_el)%id_start_pt => dr_net(cnt_el)%id_pnts(curr_pnt)%id_pnt
    ! 09/01/2025 To modify nel according to the pruning
    dr_net(cnt_el)%nel=n_pnt_A_th
    dr_net(cnt_el)%length=dr_pt( dr_net(cnt_el)%id_pnts(curr_pnt)%id_pnt )%dpl-dr_pt( dr_net(cnt_el)%id_pnts(n_pnt)%id_pnt )%dpl


   
    ! if (drpt_save == 2_ISP .or. drpt_save == 3_ISP) then
    if (drpt_save == 1_ISP .or. drpt_save >= 3_ISP) then
    ! if (drnet_save >= 2_ISP) then  ! aggiunto 07/07/2025 al posto della linea sopra
        allocate(pp%Points(n_pnt_A_th)) 
    end if
    do cnt_pnt=1,n_pnt_A_th
        curr_pnt=n_pnt-n_pnt_A_th+cnt_pnt
        i=dr_pt(dr_net(cnt_el)%id_pnts(curr_pnt)%id_pnt)%i
        j=dr_pt(dr_net(cnt_el)%id_pnts(curr_pnt)%id_pnt)%j
        !if (drpt_save == 2_ISP .or. drpt_save == 3_ISP) then
        !if (drnet_save >= 2_ISP) then  ! 18/07/2025 sostiuisce la linea sopra che non capisco. Così dovrebbe essere coerente con la linea 272
        if (drpt_save == 1_ISP .or. drpt_save >= 3_ISP) then
           pp%Points(cnt_pnt)%x=xllcorner+(j*delta_x)-delta_x/2
           pp%Points(cnt_pnt)%y=yllcorner+((N-i)*delta_y)+delta_y/2
        end if
    end do

! goto 1258
    if (rn_tj == 1_ISP) then
 !   WRITE (6,*) 'WARNING Subcatchment Ridgelines definition disabled in shapeout.f90 line 176'
    ! Procedura per definire quali sono i ridge da scrivere, ovvero quelli che si dipartono dalle junction
    ! individuate con il criterio di soglia corrente
    ! dr_pt(dr_net(cnt_el)%id_pnts(curr_pnt)%id_pnt)%junc=1_ISP  ! nel caso junc fosse in dr_pt

    ! reach last point coordinates (curr_pnt)
    i_last_dtm=dr_pt(dr_net(cnt_el)%id_pnts(curr_pnt)%id_pnt)%i
    j_last_dtm=dr_pt(dr_net(cnt_el)%id_pnts(curr_pnt)%id_pnt)%j
    ! reach second to last coordinates (curr_pnt-1)
    i_slast_dtm=dr_pt(dr_net(cnt_el)%id_pnts(curr_pnt-1)%id_pnt)%i
    j_slast_dtm=dr_pt(dr_net(cnt_el)%id_pnts(curr_pnt-1)%id_pnt)%j   
    
    i_passo_dtm=i_slast_dtm-i_last_dtm
    j_passo_dtm=j_slast_dtm-j_last_dtm

    if (i_passo_dtm == 0_ISP) then
        passo_mem=0_ISP
        i_passo=1_ISP
        j_passo=j_passo_dtm
        i_last=(i_last_dtm*2-1)-1
        i_slast=(i_slast_dtm*2-1)+1
        j_last=j_last_dtm*2-1+j_passo
        j_slast=j_slast_dtm*2-1
        set=0_ISP
        ir=i_last           
        do ic=j_last,j_slast,j_passo
           if (set == 0_ISP) then 
              if (ir >= 1 .and. ir <= N*2-1 .and. ic >= 1 .and. ic <= M*2-1) then 
                 if (associated(mat_id(ir,ic)%id_pnt)) then
                    if (associated(mat_id(ir,ic)%id_pnt,rd_pt(mat_id(ir,ic)%id_pnt)%id_pnt))  then
                        rd_pt( mat_id(ir,ic)%id_pnt )%junc=1_ISP 
                        set=1_ISP
                    end if
                 end if
              end if
           end if
        end do
        set=0_ISP
        ir=i_slast           
        do ic=j_last,j_slast,j_passo
           if (set == 0_ISP) then 
              if (ir >= 1 .and. ir <= N*2-1 .and. ic >= 1 .and. ic <= M*2-1) then 
                 if (associated(mat_id(ir,ic)%id_pnt)) then
                    if (associated(mat_id(ir,ic)%id_pnt,rd_pt(mat_id(ir,ic)%id_pnt)%id_pnt))  then
                        rd_pt( mat_id(ir,ic)%id_pnt )%junc=1_ISP                      
                        set=1_ISP
                    end if
                 end if
              end if
           end if
        end do
    else
        passo_mem=i_passo_dtm
        i_passo=i_passo_dtm
        j_passo=j_passo_dtm
        i_last=i_last_dtm*2-1+i_passo
        i_slast=i_slast_dtm*2-1
        j_last=j_last_dtm*2-1+j_passo
        j_slast=j_slast_dtm*2-1
    end if
    if (j_passo_dtm == 0_ISP) then
        passo_mem=0_ISP
        i_passo=i_passo_dtm
        j_passo=1_ISP
        i_last=i_last_dtm*2-1+i_passo
        i_slast=i_slast_dtm*2-1
        j_last=(j_last_dtm*2-1)-1
        j_slast=(j_slast_dtm*2-1)+1
        set=0_ISP
        ic=j_last  
        do ir=i_last,i_slast,i_passo
            if (set == 0_ISP) then 
               if (ir >= 1 .and. ir <= N*2-1 .and. ic >= 1 .and. ic <= M*2-1) then 
                  if (associated(mat_id(ir,ic)%id_pnt)) then
                     if (associated(mat_id(ir,ic)%id_pnt,rd_pt(mat_id(ir,ic)%id_pnt)%id_pnt))  then
                         rd_pt( mat_id(ir,ic)%id_pnt )%junc=1_ISP                      
                         set=1_ISP
                     end if
                  end if
               end if
            end if
         end do
         set=0_ISP
         ic=j_slast           
         do ir=i_last,i_slast,i_passo
            if (set == 0_ISP) then 
               if (ir >= 1 .and. ir <= N*2-1 .and. ic >= 1 .and. ic <= M*2-1) then 
                  if (associated(mat_id(ir,ic)%id_pnt)) then
                     if (associated(mat_id(ir,ic)%id_pnt,rd_pt(mat_id(ir,ic)%id_pnt)%id_pnt))  then
                         rd_pt( mat_id(ir,ic)%id_pnt )%junc=1_ISP                      
                         set=1_ISP
                     end if
                  end if
               end if
            end if
         end do
    else
        passo_mem=i_passo_dtm
        i_passo=i_passo_dtm
        j_passo=j_passo_dtm
        i_last=i_last_dtm*2-1+i_passo
        i_slast=i_slast_dtm*2-1
        j_last=j_last_dtm*2-1+j_passo
        j_slast=j_slast_dtm*2-1
    end if

    if (passo_mem == 0_ISP) then
        ! ! cardinal direction dr_net element
        ! do ir=i_last,i_slast,i_passo           
        !    do ic=j_last,j_slast,j_passo
        !       if (ir >= 1 .and. ir <= N*2-1 .and. ic >= 1 .and. ic <= M*2-1) then 
        !           if (associated(mat_id(ir,ic)%id_pnt)) then
        !              if (associated(mat_id(ir,ic)%id_pnt,rd_pt(mat_id(ir,ic)%id_pnt)%id_pnt))  then
        !                 rd_pt( mat_id(ir,ic)%id_pnt )%junc=1_ISP                      
        !              end if
        !           end if
        !       end if
        !    end do
        ! end do
    else
        ! diagonal direction dr_net element
        ! nodi posti sulla verticale ( vedi quaderno in data 01/01/2021 )
        do ir=i_last-i_passo,i_slast+i_passo,i_passo           
            ic=j_last+j_passo
            if (ir >= 1 .and. ir <= N*2-1 .and. ic >= 1 .and. ic <= M*2-1) then 
                if (associated(mat_id(ir,ic)%id_pnt)) then
                    if (associated(mat_id(ir,ic)%id_pnt,rd_pt(mat_id(ir,ic)%id_pnt)%id_pnt))  then
                         rd_pt( mat_id(ir,ic)%id_pnt )%junc=1_ISP                      
                    end if
                end if
            end if        
        end do
        ! nodi posti sull'orrizzontale ( vedi quaderno in data 01/01/2021 )
        do ic=j_last-j_passo,j_slast+j_passo,j_passo           
            ir=i_last+i_passo
            if (ir >= 1 .and. ir <= N*2-1 .and. ic >= 1 .and. ic <= M*2-1) then 
                if (associated(mat_id(ir,ic)%id_pnt)) then
                    if (associated(mat_id(ir,ic)%id_pnt,rd_pt(mat_id(ir,ic)%id_pnt)%id_pnt))  then
                         rd_pt( mat_id(ir,ic)%id_pnt )%junc=1_ISP                     
                    end if
                end if
            end if        
        end do
    end if

 
end if

 !1258 continue   

! if (drnet_save == 2_ISP .or. drnet_save == 3_ISP) then
if (drnet_save == 1_ISP .or. drnet_save >= 3_ISP) then
! if (drnet_save >= 2_ISP) then  ! aggiunto 07/07/2025 al posto della linea sopra 
    allocate(pp%Points(n_pnt_A_th)) 
    do cnt_pnt=1,n_pnt_A_th
        curr_pnt=n_pnt-n_pnt_A_th+cnt_pnt
        i=dr_pt(dr_net(cnt_el)%id_pnts(curr_pnt)%id_pnt)%i
        j=dr_pt(dr_net(cnt_el)%id_pnts(curr_pnt)%id_pnt)%j
        pp%Points(cnt_pnt)%x=xllcorner+(j*delta_x)-delta_x/2
        pp%Points(cnt_pnt)%y=yllcorner+((N-i)*delta_y)+delta_y/2
    end do
    pp%ShapeType=3
    !pp%numPoints=n_pnt
    pp%numPoints=n_pnt_A_th
    call ScriviPolyline(pp)
    call Add_Record(db)     
    call Set_Field(db,'id_ch',dr_net(cnt_el)%id_ch)    
    call Set_Field(db,'id_start',dr_net(cnt_el)%id_start_pt)         
    call Set_Field(db,'id_end',dr_net(cnt_el)%id_end_pt)                       
    call Set_Field(db,'length',dr_net(cnt_el)%length)      
    call Set_Field(db,'id_ch_out',dr_net(cnt_el)%id_ch_out)
    ! call Set_Field(db,'flag_tmp',dr_net(cnt_el)%n_jun)
    call Set_Field(db,'id_ch_main',dr_net(cnt_el)%id_path(dr_net(cnt_el)%n_path))   !  CORRETTO da scommentare        
    ! call Set_Field(db,'A_out_ci',(dr_pt( dr_net(cnt_el)%id_pnts(n_pnt-n_pnt_A_th+1)%id_pnt )%A_in+1)*delta_x*delta_y ) 
    ! call Set_Field(db,'nc_out_ci',dr_pt( dr_net(cnt_el)%id_pnts(n_pnt-n_pnt_A_th+1_ISP)%id_pnt )%A_in+1_ISP)     
    call Set_Field(db,'A_out',dr_pt( dr_net(cnt_el)%id_pnts(n_pnt-1_ISP)%id_pnt )%A_in*delta_x*delta_y )     !da commentare per salvare thelweg_net senza saddle spill
    call Set_Field(db,'hso',dr_net(cnt_el)%hso)         !da commentare per salvare thelweg_net senza saddle spill
    call Set_Field(db,'n_jun',dr_net(cnt_el)%n_jun)     !da commentare per salvare thelweg_net senza saddle spill
    ! if (associated(dr_net(cnt_el)%id_endo)) then
    !   call Set_Field(db,'id_endo',dr_net(cnt_el)%id_endo) 
    ! end if
    call Scrivi_Record(db)
    deallocate(pp%Points)
end if

    ! if (drnet_save == 1_ISP .or. drnet_save == 2_ISP) then 
    if (drnet_save >= 2_ISP) then  ! bin = 2, shp+bin 3 , shp+shp_se+bin 4 
    ! if (drnet_save <= 2_ISP .or. drnet_save == 4_ISP) then  ! aggiunto 07/07/2025 al posto della linea sopra 
   !  WRITE(6,*)
   !  WRITE(6,*) '-------------------------------------'
   !  WRITE(6,*) 'cnt_el = ',cnt_el    
  !  WRITE(6,*) 'dr_net(cnt_el)%id_ch',dr_net(cnt_el)%id_ch
       write(2239) dr_net(cnt_el)%id_ch   

       write(2239) dr_net(cnt_el)%nel    
  !  WRITE(6,*) 'dr_net(cnt_el)%id_start_pt = ',dr_net(cnt_el)%id_start_pt             
       write(2239) dr_net(cnt_el)%id_start_pt 
  !   WRITE(6,*)   ' dr_net(cnt_el)%id_end_pt = ',dr_net(cnt_el)%id_end_pt    
       write(2239) dr_net(cnt_el)%id_end_pt       
 !WRITE(6,*)  'dr_net(cnt_el)%length =',dr_net(cnt_el)%length     
       write(2239) dr_net(cnt_el)%length       
 !WRITE(6,*) 'dr_net(cnt_el)%id_ch_out =',dr_net(cnt_el)%id_ch_out
       write(2239) dr_net(cnt_el)%id_ch_out
       write(2239) dr_net(cnt_el)%id_path(dr_net(cnt_el)%n_path)  ! dr_net(cnt_el)%id_ch_main
! WRITE(6,*) 'dr_net(cnt_el)%n_jun = ',dr_net(cnt_el)%n_jun      
!         write(2239) dr_net(cnt_el)%n_jun
!         if (dr_net(cnt_el)%n_jun > 0) then
!           do cnt_jun=1,dr_net(cnt_el)%n_jun
! WRITE(6,*) 'dr_net(cnt_el)%id_in(cnt_jun)%id_ch = ',dr_net(cnt_el)%id_in(cnt_jun)%id_ch
!              write(2239) dr_net(cnt_el)%id_in(cnt_jun)%id_ch
!           end do
!         else
!            write(2239) 0_ISP
!         end if    
!WRITE(6,*) 'dr_net(cnt_el)%n_path =',dr_net(cnt_el)%n_path
!       write(2239) dr_net(cnt_el)%n_path       
!WRITE(6,*) 'dr_net(cnt_el)%id_path = ',dr_net(cnt_el)%id_path
!       write(2239) dr_net(cnt_el)%id_path
!       if (associated(dr_net(cnt_el)%id_endo)) then
! WRITE(6,*) 'dr_net(cnt_el)%id_endo =',dr_net(cnt_el)%id_endo
!          write(2239) dr_net(cnt_el)%id_endo
 !      else
!WRITE(6,*)  'dr_net(cnt_el)%id_endo =',0_ISP
      !     write(2239) 0_ISP
      !  end if
! WRITE(6,*)  'dr_net(cnt_el)%sso = ', dr_net(cnt_el)%sso     
!        write(2239) dr_net(cnt_el)%sso
!WRITE(6,*)  'dr_net(cnt_el)%hso = ', dr_net(cnt_el)%hso
!       write(2239) dr_net(cnt_el)%hso
!WRITE(6,*)  'A_out =', dr_pt( dr_net(cnt_el)%id_pnts(n_pnt-1_ISP)%id_pnt )%A_in*delta_x*delta_y
       write(2239) dr_pt( dr_net(cnt_el)%id_pnts(n_pnt-1_ISP)%id_pnt )%A_in*delta_x*delta_y 
    end if 

   else     !    if (n_pnt_A_th > 1_ISP) then

   ! if (drnet_save == 1_ISP .or. drnet_save == 2_ISP) then
   if (drnet_save >= 2_ISP) then  ! bin = 2, shp+bin 3 , shp+shp_se+bin 4 
   ! if (drnet_save <= 2_ISP .or. drnet_save == 4_ISP) then  ! aggiunto 07/07/2025 al posto della linea sopra   
   !  WRITE(6,*)
   !  WRITE(6,*) '-------------------------------------'
   !  WRITE(6,*) 'cnt_el = ',cnt_el    
  !  WRITE(6,*) 'dr_net(cnt_el)%id_ch',dr_net(cnt_el)%id_ch
       write(2239)  0 ! dr_net(cnt_el)%id_ch   

       write(2239)  0 ! dr_net(cnt_el)%nel    
  !  WRITE(6,*) 'dr_net(cnt_el)%id_start_pt = ',dr_net(cnt_el)%id_start_pt             
       write(2239) 0  ! dr_net(cnt_el)%id_start_pt 
  !   WRITE(6,*)   ' dr_net(cnt_el)%id_end_pt = ',dr_net(cnt_el)%id_end_pt    
       write(2239) 0 ! dr_net(cnt_el)%id_end_pt       
 !WRITE(6,*)  'dr_net(cnt_el)%length =',dr_net(cnt_el)%length     
       write(2239) 0.0E0 ! dr_net(cnt_el)%length       
 !WRITE(6,*) 'dr_net(cnt_el)%id_ch_out =',dr_net(cnt_el)%id_ch_out
       write(2239) 0    ! dr_net(cnt_el)%id_ch_out
       write(2239) 0    ! dr_net(cnt_el)%id_ch_main
! WRITE(6,*) 'dr_net(cnt_el)%n_jun = ',dr_net(cnt_el)%n_jun      
!         write(2239) dr_net(cnt_el)%n_jun
!         if (dr_net(cnt_el)%n_jun > 0) then
!           do cnt_jun=1,dr_net(cnt_el)%n_jun
! WRITE(6,*) 'dr_net(cnt_el)%id_in(cnt_jun)%id_ch = ',dr_net(cnt_el)%id_in(cnt_jun)%id_ch
!              write(2239) dr_net(cnt_el)%id_in(cnt_jun)%id_ch
!           end do
!         else
!            write(2239) 0_ISP
!         end if    
!WRITE(6,*) 'dr_net(cnt_el)%n_path =',dr_net(cnt_el)%n_path
!       write(2239) dr_net(cnt_el)%n_path       
!WRITE(6,*) 'dr_net(cnt_el)%id_path = ',dr_net(cnt_el)%id_path
!       write(2239) dr_net(cnt_el)%id_path
!       if (associated(dr_net(cnt_el)%id_endo)) then
! WRITE(6,*) 'dr_net(cnt_el)%id_endo =',dr_net(cnt_el)%id_endo
!          write(2239) dr_net(cnt_el)%id_endo
 !      else
!WRITE(6,*)  'dr_net(cnt_el)%id_endo =',0_ISP
      !     write(2239) 0_ISP
      !  end if
! WRITE(6,*)  'dr_net(cnt_el)%sso = ', dr_net(cnt_el)%sso     
!        write(2239) dr_net(cnt_el)%sso
!WRITE(6,*)  'dr_net(cnt_el)%hso = ', dr_net(cnt_el)%hso
!       write(2239) dr_net(cnt_el)%hso
!WRITE(6,*)  'A_out =', dr_pt( dr_net(cnt_el)%id_pnts(n_pnt-1_ISP)%id_pnt )%A_in*delta_x*delta_y
       write(2239) 0.0E0   ! dr_pt( dr_net(cnt_el)%id_pnts(n_pnt-1_ISP)%id_pnt )%A_in*delta_x*delta_y 
    end if 


    end if  !   if (n_pnt_A_th > 1_ISP) then
    end if  !   if (dr_net(cnt_el)%hso >= hso_th) then ! 
    
    perc=real(cnt_el)/real(n_drnet)
    if (floor(perc*100) >= cnt_perc) then
       write(6,'(a,i6,a)') ''//achar(27)//'[38;2;253;252;187m ',int(cnt_perc),'% completed'//achar(27)//'[0m'
       cnt_perc=cnt_perc+step       
    end if

end do

! if (drnet_save == 2_ISP .or. drnet_save == 3_ISP) then
if (drnet_save == 1_ISP .or. drnet_save >= 3_ISP) then  ! shp = 1, shp+bin 3 , shp+shp_se+bin 4
!if (drnet_save >= 2_ISP) then  ! aggiunto 07/07/2025 al posto della linea sopra 
   call ChiudiScrittura()
   call CloseDBf(db) 
end if

! if (drnet_save == 1_ISP .or. drnet_save == 2_ISP) then
if (drnet_save >= 2_ISP) then ! bin = 2, shp+bin 3 , shp+shp_se+bin 4 
! if (drnet_save <= 2_ISP .or. drnet_save == 4_ISP) then  ! aggiunto 07/07/2025 al posto della linea sopra 
   !rewind(2239)
   !write(2239) cnt_el_pruned 
   close (2239)
end if

if (n_rs > 0_ISP) then
    write(6,*) 'writing file river_sections.shp'
    
    nomeSHP='river_sections'
    
    call IniziaScrittura(nomeSHP,1) ! 1 Points

    call ResetCampi()
    call SetCampo('id_rs','N',10,0)  ! nella v3.3.1 c'è l'ho aggiunto anche qui
    call SetCampo('id_pnt','N',10,0)
    call SetCampo('i','N',10,0)
    call SetCampo('j','N',10,0)
    call SetCampo('Z','F',15,2)
    call SetCampo('A_in (km2)','F',15,2)
    call SetCampo('upl','F',15,2)
    call SetCampo('dpl','F',15,2)

    if (.not. CreaFileDb(trim(nomeSHP)//".DBF") ) STOP "Fallito creadb"
    
    call InitDbf(TRIM(nomeSHP)//".DBF", db, ConsentiScrittura= .TRUE.)

    !cnt_perc=10_ISP    

    do cnt_el=1,n_rs
        allocate(pp%Points(1))
        ! i=nint((rs_y(cnt_el)-yllcorner-(delta_y/2))/delta_y)  commentati il 16/06/2024 forse non servono ci sono quelli sotto
        ! j=nint((rs_x(cnt_el)-xllcorner-(delta_x/2))/delta_x)  commentati il 16/06/2024 forse non servono ci sono quelli sotto

        i=nint(yllcorner-rs_y(cnt_el)+N*delta_y+delta_y/2)/delta_y
        j=nint((rs_x(cnt_el)-xllcorner+delta_x/2)/delta_x)
        pp%Points(1)%x=xllcorner+(j*delta_x)-delta_x/2
        pp%Points(1)%y=yllcorner+((N-i)*delta_y)+delta_y/2        
        ! reach second to last coordinates (curr_pnt-1)
        i_slast_dtm=i
        j_slast_dtm=j 
        i=i*2-1
        j=j*2-1

        ! Definito il punto della sezione, devo andare a cercare il punto a valle            


        ! reach last point coordinates (curr_pnt)
        !i_last_dtm=dr_pt( dr_pt( mat_id(i,j)%id_pnt )%fldir )%i  ! originale, ma ci possono esser edei valori nulli
        !j_last_dtm=dr_pt( dr_pt( mat_id(i,j)%id_pnt )%fldir )%j  ! originale, ma ci possono esser edei valori nulli
        
        !Sostituiscono le due righe sopra, fldir_ss dovrebbe sempre essere diverso da zero
        !if (dr_pt( dr_pt( mat_id(i,j)%id_pnt )%fldir_ss > 0_ISP)) then    ! non è essenziale ma mi da un errore    
           i_last_dtm=dr_pt( dr_pt( mat_id(i,j)%id_pnt )%fldir_ss )%i
           j_last_dtm=dr_pt( dr_pt( mat_id(i,j)%id_pnt )%fldir_ss )%j  
        !else
        !   write(6,*) 'shapeout.f90 line 455'
        !   write(6,*) 'flow direction equal to zero'
        !end if

        i_passo_dtm=i_slast_dtm-i_last_dtm
        j_passo_dtm=j_slast_dtm-j_last_dtm

        if (i_passo_dtm == 0_ISP) then
            passo_mem=0_ISP
            i_passo=1_ISP
            j_passo=j_passo_dtm
            i_last=(i_last_dtm*2-1)-1
            i_slast=(i_slast_dtm*2-1)+1
            j_last=j_last_dtm*2-1+j_passo
            j_slast=j_slast_dtm*2-1
            set=0_ISP
            ir=i_last           
            do ic=j_last,j_slast,j_passo 
               if (set == 0_ISP) then 
                  if (ir >= 1 .and. ir <= N*2-1 .and. ic >= 1 .and. ic <= M*2-1) then 
                     if (associated(mat_id(ir,ic)%id_pnt)) then
                        if (associated(mat_id(ir,ic)%id_pnt,rd_pt(mat_id(ir,ic)%id_pnt)%id_pnt))  then
                            rd_pt( mat_id(ir,ic)%id_pnt )%junc=1_ISP                      
                            set=1_ISP
                        end if
                     end if
                  end if
               end if
            end do
            set=0_ISP
            ir=i_slast          
            do ic=j_last,j_slast,j_passo
               if (set == 0_ISP) then 
                  if (ir >= 1 .and. ir <= N*2-1 .and. ic >= 1 .and. ic <= M*2-1) then 
                     if (associated(mat_id(ir,ic)%id_pnt)) then
                        if (associated(mat_id(ir,ic)%id_pnt,rd_pt(mat_id(ir,ic)%id_pnt)%id_pnt))  then
                            rd_pt( mat_id(ir,ic)%id_pnt )%junc=1_ISP                      
                            set=1_ISP
                        end if
                     end if
                  end if
               end if
            end do
        else
            passo_mem=i_passo_dtm
            i_passo=i_passo_dtm
            j_passo=j_passo_dtm
            i_last=i_last_dtm*2-1+i_passo
            i_slast=i_slast_dtm*2-1
            j_last=j_last_dtm*2-1+j_passo
            j_slast=j_slast_dtm*2-1
        end if
        if (j_passo_dtm == 0_ISP) then
            passo_mem=0_ISP
            i_passo=i_passo_dtm
            j_passo=1_ISP
            i_last=i_last_dtm*2-1+i_passo
            i_slast=i_slast_dtm*2-1
            j_last=(j_last_dtm*2-1)-1
            j_slast=(j_slast_dtm*2-1)+1
            set=0_ISP
            ic=j_last  
            do ir=i_last,i_slast,i_passo
                if (set == 0_ISP) then 
                   if (ir >= 1 .and. ir <= N*2-1 .and. ic >= 1 .and. ic <= M*2-1) then 
                      if (associated(mat_id(ir,ic)%id_pnt)) then
                         if (associated(mat_id(ir,ic)%id_pnt,rd_pt(mat_id(ir,ic)%id_pnt)%id_pnt))  then
                             rd_pt( mat_id(ir,ic)%id_pnt )%junc=1_ISP                      
                             set=1_ISP
                         end if
                      end if
                   end if
                end if
             end do
             set=0_ISP
             ic=j_slast           
             do ir=i_last,i_slast,i_passo
                if (set == 0_ISP) then 
                   if (ir >= 1 .and. ir <= N*2-1 .and. ic >= 1 .and. ic <= M*2-1) then 
                      if (associated(mat_id(ir,ic)%id_pnt)) then
                         if (associated(mat_id(ir,ic)%id_pnt,rd_pt(mat_id(ir,ic)%id_pnt)%id_pnt))  then
                             rd_pt( mat_id(ir,ic)%id_pnt )%junc=1_ISP                      
                             set=1_ISP
                         end if
                      end if
                   end if
                end if
             end do
        else
            passo_mem=i_passo_dtm
            i_passo=i_passo_dtm
            j_passo=j_passo_dtm
            i_last=i_last_dtm*2-1+i_passo
            i_slast=i_slast_dtm*2-1
            j_last=j_last_dtm*2-1+j_passo
            j_slast=j_slast_dtm*2-1
        end if
        if (passo_mem == 0_ISP) then
            ! ! cardinal direction dr_net element
            ! do ir=i_last,i_slast,i_passo           
            !    do ic=j_last,j_slast,j_passo
            !       if (ir >= 1 .and. ir <= N*2-1 .and. ic >= 1 .and. ic <= M*2-1) then 
            !           if (associated(mat_id(ir,ic)%id_pnt)) then
            !              if (associated(mat_id(ir,ic)%id_pnt,rd_pt(mat_id(ir,ic)%id_pnt)%id_pnt))  then
            !                 rd_pt( mat_id(ir,ic)%id_pnt )%junc=1_ISP                      
            !              end if
            !           end if
            !       end if
            !    end do
            ! end do
        else
            ! diagonal direction dr_net element
            ! nodi posti sulla verticale ( vedi quaderno in data 01/01/2021 )
            do ir=i_last-i_passo,i_slast+i_passo,i_passo           
                ic=j_last+j_passo
                if (ir >= 1 .and. ir <= N*2-1 .and. ic >= 1 .and. ic <= M*2-1) then 
                    if (associated(mat_id(ir,ic)%id_pnt)) then
                        if (associated(mat_id(ir,ic)%id_pnt,rd_pt(mat_id(ir,ic)%id_pnt)%id_pnt))  then
                             rd_pt( mat_id(ir,ic)%id_pnt )%junc=1_ISP                      
                        end if
                    end if
                end if        
            end do
            ! nodi posti sull'orrizzontale ( vedi quaderno in data 01/01/2021 )
            do ic=j_last-j_passo,j_slast+j_passo,j_passo           
                ir=i_last+i_passo
                if (ir >= 1 .and. ir <= N*2-1 .and. ic >= 1 .and. ic <= M*2-1) then 
                    if (associated(mat_id(ir,ic)%id_pnt)) then
                        if (associated(mat_id(ir,ic)%id_pnt,rd_pt(mat_id(ir,ic)%id_pnt)%id_pnt))  then
                             rd_pt( mat_id(ir,ic)%id_pnt )%junc=1_ISP                    
                        end if
                    end if
                end if        
            end do
        end if
        pp%ShapeType=1
        pp%numPoints=1
        call ScriviPolyline(pp)
        call Add_Record(db) 
        call Set_Field(db,'id_pnt',dr_pt(mat_id(i,j)%id_pnt)%id_pnt)
        call Set_Field(db,'i',dr_pt(mat_id(i,j)%id_pnt)%i) 
        call Set_Field(db,'j',dr_pt(mat_id(i,j)%id_pnt)%j) 
        call Set_Field(db,'Z',dr_pt(mat_id(i,j)%id_pnt)%Z)  
        call Set_Field(db,'A_in (km2)',dr_pt(mat_id(i,j)%id_pnt)%A_in*delta_x*delta_y/1e6)
        call Set_Field(db,'upl',dr_pt(mat_id(i,j)%id_pnt)%upl) 
        call Set_Field(db,'dpl',dr_pt(mat_id(i,j)%id_pnt)%dpl) 
        call Scrivi_Record(db)
        deallocate(pp%Points)
        
        ! perc=real(cnt_el)/real(n_drnet)
        ! if (floor(perc*100) >= cnt_perc) then
        !    write(6,'(a,i6,a)') ''//achar(27)//'[38;2;253;252;187m ',int(cnt_perc),'% completed'//achar(27)//'[0m'
        !    cnt_perc=cnt_perc+step       
        ! end if
    
    end do
    
    call ChiudiScrittura()
    call CloseDBf(db) 
    end if  ! if (n_rs > 0_ISP) then
    !---------------------------------------------------------------------

end if  ! if (drnet_save == 1_ISP) then
    
    
!---------------------------------------------------------------------
case (4)  ! ENDORHEIC POINTS
if (endo_save == 1_ISP) then
write(6,*) 'writing file endo_pnt.shp'

nomeSHP='endo_pnt'

call IniziaScrittura(nomeSHP,1) ! 1 Points

call ResetCampi()    
call SetCampo('id_pnt','N',10,0)  
call SetCampo('endo','N',10,0)
!call SetCampo('endo','C',10,0)

if (.not. CreaFileDb(trim(nomeSHP)//".DBF") ) STOP "Fallito creadb"

call InitDbf(TRIM(nomeSHP)//".DBF", db, ConsentiScrittura= .TRUE.)

cnt_perc=10_ISP    
do cnt_el=1,n_enpt
    allocate(pp%Points(1))     
    i=dr_pt(endo_pt(cnt_el)%id_pnt)%i
    j=dr_pt(endo_pt(cnt_el)%id_pnt)%j  
    pp%Points(1)%x=xllcorner+(j*delta_x)-delta_x/2
    pp%Points(1)%y=yllcorner+((N-i)*delta_y)+delta_y/2
    pp%ShapeType=1
    pp%numPoints=1
    call ScriviPolyline(pp)      
    call Add_Record(db) 
    call Set_Field(db,'id_pnt',endo_pt(cnt_el)%id_pnt)  
    call Set_Field(db,'endo',endo_pt(cnt_el)%bas_type) 
    call Scrivi_Record(db)
    deallocate(pp%Points)

    perc=real(cnt_el)/real(n_enpt)
    if (floor(perc*100) >= cnt_perc) then
       write(6,'(a,i6,a)') ''//achar(27)//'[38;2;253;252;187m ',int(cnt_perc),'% completed'//achar(27)//'[0m'
       cnt_perc=cnt_perc+step       
    end if

end do

call ChiudiScrittura()
call CloseDBf(db) 
end if


!---------------------------------------------------------------------
case (5)  !  SADDLE POINTS
if (saddle_save == 1_ISP) then
write(6,*) 'writing file saddle_spill_pnt.shp'

nomeSHP='saddle_spill_pnt'

call IniziaScrittura(nomeSHP,1) ! 1 Points

call ResetCampi()
call SetCampo('id_rdpt','N',10,0)
!call SetCampo('i','N',10,0)
!call SetCampo('j','N',10,0)
call SetCampo('Z','F',15,2)
call SetCampo('id_endo','N',15,0)
call SetCampo('id_out','N',15,0)
call SetCampo('id_rdpt2','N',10,0)
call SetCampo('a_endo','N',10,0)

if (.not. CreaFileDb(trim(nomeSHP)//".DBF") ) STOP "Fallito creadb"

call InitDbf(TRIM(nomeSHP)//".DBF", db, ConsentiScrittura= .TRUE.)
cnt_perc=10_ISP
do cnt_el=1,n_sdlpt
    !if(sdl_pt(cnt_el)%id_rdpt2 > 0_ISP .and. sdl_pt(cnt_el)%A_endo > ncell_th) then
    if (sdl_pt(cnt_el)%id_rdpt2 > 0_ISP)  then    
        rd_pt(sdl_pt(cnt_el)%id_rdpt)%junc=1_ISP
        rd_pt(sdl_pt(cnt_el)%id_rdpt2)%junc=1_ISP
        allocate(pp%Points(1)) 
        i=rd_pt(sdl_pt(cnt_el)%id_rdpt)%i
        j=rd_pt(sdl_pt(cnt_el)%id_rdpt)%j
        !pp%Points(1)%x=xllcorner+(j*delta_x)-delta_x/2
        !pp%Points(1)%y=yllcorner+((N-i)*delta_y)+delta_y/2
        pp%Points(1)%x=xllcorner+(j*delta_x/2)
        pp%Points(1)%y=yllcorner+((2*N-i)*delta_y/2)
        pp%ShapeType=1
        pp%numPoints=1
        call ScriviPolyline(pp)
        call Add_Record(db)     
        call Set_Field(db,'id_rdpt',sdl_pt(cnt_el)%id_rdpt)
!       call Set_Field(db,'i',rd_pt(cnt_el)%i)
!       call Set_Field(db,'j',rd_pt(cnt_el)%j)
        call Set_Field(db,'Z',rd_pt(sdl_pt(cnt_el)%id_rdpt)%Z)
        if (associated(sdl_pt(cnt_el)%id_cis_endo)) then       
           call Set_Field(db,'id_endo',sdl_pt(cnt_el)%id_cis_endo)
           call Set_Field(db,'id_out',sdl_pt(cnt_el)%id_trans_out)
        else 
           call Set_Field(db,'id_endo',0)
           call Set_Field(db,'id_out',0)
        end if
        call Set_Field(db,'id_rdpt2',sdl_pt(cnt_el)%id_rdpt2)
        call Set_Field(db,'a_endo',sdl_pt(cnt_el)%a_endo)
        call Scrivi_Record(db)
        deallocate(pp%Points)
    end if

    perc=real(cnt_el)/real(n_sdlpt)
    if (floor(perc*100) >= cnt_perc) then
       write(6,'(a,i6,a)') ''//achar(27)//'[38;2;253;252;187m ',int(cnt_perc),'% completed'//achar(27)//'[0m'
       cnt_perc=cnt_perc+step       
    end if

end do

call ChiudiScrittura()
call CloseDBf(db) 
end if
 

!---------------------------------------------------------------------
case (6)  !  SADDLE SPILL NETWORK
if (spill_save == 1_ISP) then
write(6,*) 'writing file saddle_spill_net.shp'

nomeSHP='saddle_spill_net'

call IniziaScrittura(nomeSHP,3) ! 3 Polyline

call ResetCampi()
call SetCampo('nel','N',10,0)

if (.not. CreaFileDb(trim(nomeSHP)//".DBF") ) STOP "Fallito creadb"

call InitDbf(TRIM(nomeSHP)//".DBF", db, ConsentiScrittura= .TRUE.)

do cnt_el=1,n_outnet
    n_pnt=out_net(cnt_el)%nel
    allocate(pp%Points(n_pnt))
    do cnt_pnt=1,n_pnt
        i=dr_pt(out_net(cnt_el)%id_pnts(cnt_pnt)%id_pnt)%i
        j=dr_pt(out_net(cnt_el)%id_pnts(cnt_pnt)%id_pnt)%j
        pp%Points(cnt_pnt)%x=xllcorner+(j*delta_x)-delta_x/2
        pp%Points(cnt_pnt)%y=yllcorner+((N-i)*delta_y)+delta_y/2
    end do   
    pp%ShapeType=3
    pp%numPoints=n_pnt
    call ScriviPolyline(pp)
    call Add_Record(db) 
    call Set_Field(db,'nel',n_pnt)
    call Scrivi_Record(db)
    deallocate(pp%Points)
end do

do cnt_el=1,n_sdlpt
    if (associated(sdl_pt(cnt_el)%id_cis_endo)) then 
        allocate(pp%Points(2))
        i=dr_pt(sdl_pt(cnt_el)%id_cis_endo)%i
        j=dr_pt(sdl_pt(cnt_el)%id_cis_endo)%j
        pp%Points(1)%x=xllcorner+(j*delta_x)-delta_x/2
        pp%Points(1)%y=yllcorner+((N-i)*delta_y)+delta_y/2
        i=dr_pt(sdl_pt(cnt_el)%id_trans_out)%i
        j=dr_pt(sdl_pt(cnt_el)%id_trans_out)%j
        pp%Points(2)%x=xllcorner+(j*delta_x)-delta_x/2
        pp%Points(2)%y=yllcorner+((N-i)*delta_y)+delta_y/2
        pp%ShapeType=3
        pp%numPoints=2
        call ScriviPolyline(pp)
        call Add_Record(db)  
        call Set_Field(db,'nel',2)
        call Scrivi_Record(db)
        deallocate(pp%Points)
    end if
end do

call ChiudiScrittura()
call CloseDBf(db) 
end if

!---------------------------------------------------------------------
case (7)  ! RIDGE POINTS
! if rdpt_save == 1_ISP only ridge_pnt.bin is saved
! if rdpt_save == 2_ISP ridge_pnt.bin and ridge_pnt.shp are saved
! if rdpt_save == 3_ISP only ridge_pnt.shp is saved
    
if (rdpt_save == 1_ISP) then 
   write(6,*) 'writing file ridge_pnt.bin'
   open(2239,file='ridge_pnt.bin',access='stream',status='replace',form='unformatted')
   write(2239) n_drpt
end if

if (rdpt_save == 2_ISP) then 
   write(6,*) 'writing file ridge_pnt.bin and ridge_pnt.shp'
   open(2239,file='ridge_pnt.bin',access='stream',status='replace',form='unformatted')
   write(2239) n_rdpnt
end if 

if (rdpt_save == 3_ISP) then 
   write(6,*) 'writing file ridge_pnt.shp'
end if 

if (rdpt_save == 2_ISP .or. rdpt_save >= 3_ISP) then 
   nomeSHP='ridge_pnt'
    
   call IniziaScrittura(nomeSHP,1) ! 1 Points
    
   call ResetCampi()
   call SetCampo('id_pnt','N',10,0)
   call SetCampo('i','N',10,0)
   call SetCampo('j','N',10,0)
   call SetCampo('Z','F',15,2)
   call SetCampo('mut_dist','F',15,2)
   call SetCampo('id_drpt1','N',10,0)
   call SetCampo('id_drpt2','N',10,0)
   call SetCampo('id_sdl','N',10,0)
   call SetCampo('nen','N',5,0)
   call SetCampo('junc','N',5,0)
   call SetCampo('n_ptsa','F',15,2)
    
   if (.not. CreaFileDb(trim(nomeSHP)//".DBF") ) STOP "Fallito creadb"
    
   call InitDbf(TRIM(nomeSHP)//".DBF", db, ConsentiScrittura= .TRUE.)
end if

cnt_perc=10_ISP
    
do cnt_el=1,n_rdpnt
   i=rd_pt(cnt_el)%i
   j=rd_pt(cnt_el)%j 

   if (rdpt_save == 1_ISP .or. rdpt_save == 2_ISP) then
      write(2239) rd_pt(cnt_el)%id_pnt
      write(2239) rd_pt(cnt_el)%i
      write(2239) rd_pt(cnt_el)%j
      write(2239) rd_pt(cnt_el)%Z
      write(2239) rd_pt(cnt_el)%md
      write(2239) rd_pt(cnt_el)%id_drpt1
      if (associated(rd_pt(cnt_el)%id_drpt2)) then
         write(2239) rd_pt(cnt_el)%id_drpt2
      else 
         write(2239) 0_ISP
      end if
      write(2239) rd_pt(cnt_el)%nen
      write(2239) rd_pt(cnt_el)%n_jun
      ! if (rd_pt(cnt_el)%n_jun > 0_ISP) then
      !    write(2239) rd_pt(cnt_el)%id_neigh(1)
      ! end if
      if (associated(rd_pt(cnt_el)%id_sdl)) then
         write(2239) rd_pt(cnt_el)%id_sdl
      else 
         write(2239) 0_ISP
      end if
      write(2239) rd_pt(cnt_el)%nrdl
      ! if (rd_pt(cnt_el)%nrdl > 0_ISP) then
      !    write(2239) rd_pt(cnt_el)%id_rdl(1)
      ! end if
      write(2239) rd_pt(cnt_el)%junc
      write(2239) rd_pt(cnt_el)%n_ptsa*0.5*delta_x*delta_y ! each n_ptsa worth half dem cell
   end if 


   if (rdpt_save == 2_ISP .or. rdpt_save == 3_ISP) then 
        allocate(pp%Points(1)) 
        pp%Points(1)%x=xllcorner+(j*delta_x/2)
        pp%Points(1)%y=yllcorner+((2*N-i)*delta_y/2)
        pp%ShapeType=1
        pp%numPoints=1
        call ScriviPolyline(pp)
        call Add_Record(db)    
        call Set_Field(db,'id_pnt',rd_pt(cnt_el)%id_pnt)  
        call Set_Field(db,'i',rd_pt(cnt_el)%i)  
        call Set_Field(db,'j',rd_pt(cnt_el)%j)   
        call Set_Field(db,'Z',rd_pt(cnt_el)%Z)      
        call Set_Field(db,'mut_dist',rd_pt(cnt_el)%md)  
        call Set_Field(db,'id_drpt1',rd_pt(cnt_el)%id_drpt1)    
        if (associated(rd_pt(cnt_el)%id_drpt2)) then
           call Set_Field(db,'id_drpt2',rd_pt(cnt_el)%id_drpt2)
        else 
           call Set_Field(db,'id_drpt2', 0)
        end if
        if (associated(rd_pt(cnt_el)%id_sdl)) then
           call Set_Field(db,'id_sdl',rd_pt(cnt_el)%id_sdl)
        else 
           call Set_Field(db,'id_sdl', 0)
        end if 
        call Set_Field(db,'nen',rd_pt(cnt_el)%n_jun)  
        call Set_Field(db,'junc',rd_pt(cnt_el)%junc)  
        call Set_Field(db,'n_ptsa',rd_pt(cnt_el)%n_ptsa*0.5*delta_x*delta_y) ! each n_ptsa worth half dem cell  
        call Scrivi_Record(db)
        deallocate(pp%Points)
   end if   ! if (rdpt_save == 2_ISP .or. rdpt_save == 3_ISP)

   perc=real(cnt_el)/real(n_rdpnt)
   if (floor(perc*100) >= cnt_perc) then
      write(6,'(a,i6,a)') ''//achar(27)//'[38;2;253;252;187m ',int(cnt_perc),'% completed'//achar(27)//'[0m'
      cnt_perc=cnt_perc+step       
   end if
    
end do

if (rdpt_save == 1_ISP .or. rdpt_save == 2_ISP) then    
   close (2239)
end if

if (rdpt_save == 2_ISP .or. rdpt_save == 3_ISP) then 
   call ChiudiScrittura()
   call CloseDBf(db) 
end if


!---------------------------------------------------------------------
case (8)  ! RIDGE NETWORK

!-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-
if (bas_flp == 0) then

! To trace ridge netowork in natural river basins    
! Per tracciare ridge network che partono dalle biforcazioni o dalle selle di uscita dei bacini endoreici
! per tracciare ridge network in zone di pianura o nel test_endo vedi blocco sotto (case (1))

!goto 1875

! if rdnet_save == 1_ISP only ridge_net.shp is saved
! if rdnet_save == 2_ISP only ridge_net.bin is saved
! if rdnet_save == 3_ISP ridge_net.shp and ridge_net.bin are saved

if (rdnet_save == 1_ISP) then 
   write(6,*) 'writing file ridge_net.shp'
end if 

if (rdnet_save == 2_ISP) then 
   write(6,*) 'writing file ridge_net.bin'
   open(2239,file='ridge_net.bin',access='stream',status='replace',form='unformatted')
   write(2239) n_drpt
end if    

if (rdnet_save == 3_ISP) then 
   write(6,*) 'writing file ridge_net.shp and ridge_net.bin'
   open(2239,file='ridge_net.bin',access='stream',status='replace',form='unformatted')
   write(2239) n_rdpnt
end if 


! if (rdnet_save == 2_ISP .or. rdnet_save == 3_ISP) then 
if (rdnet_save == 1_ISP .or. rdnet_save >= 3_ISP) then 
nomeSHP='ridge_net'

call IniziaScrittura(nomeSHP,3) ! 3 Polyline

call ResetCampi()
call SetCampo('id_rdl','N',10,0)
call SetCampo('length','F',18,2)
call SetCampo('Zmean','F',15,2)
call SetCampo('nrdpt_down','N',10,0)
call SetCampo('Zmean_down','F',15,2)
call SetCampo('Z_diff','F',15,2)
call SetCampo('A_in','F',15,2)
call SetCampo('A_in_min','F',15,2)
call SetCampo('jun_el','N',10,0)
! call SetCampo('hso','N',10,0)

if (.not. CreaFileDb(trim(nomeSHP)//".DBF") ) STOP "Fallito creadb"

call InitDbf(TRIM(nomeSHP)//".DBF", db, ConsentiScrittura= .TRUE.)

cnt_perc=10_ISP
do cnt_el=1,n_rdnet  
    if (rd_net(cnt_el)%jun_el > 0_ISP) then ! questo è quello ORIGINALE per delineare solo i bacini   
    n_pnt=rd_net(cnt_el)%nel-rd_net(cnt_el)%jun_el+1   ! se si devono fare delle connessioni tra spezzoni di ridge, va bene per definire i crinali dei bacini non e endo
    allocate(pp%Points(n_pnt))  
    do cnt_pnt=rd_net(cnt_el)%jun_el,rd_net(cnt_el)%nel    
        i=rd_pt(rd_net(cnt_el)%id_pnts(cnt_pnt)%id_pnt)%i
        j=rd_pt(rd_net(cnt_el)%id_pnts(cnt_pnt)%id_pnt)%j
        cnt_pp=cnt_pnt-rd_net(cnt_el)%jun_el+1 ! se si devono fare delle connessioni tra spezzoni di ridge, va bene per definire i crinali dei bacini non e endo               
        pp%Points(cnt_pp)%x=xllcorner+(j*delta_x/2)
        pp%Points(cnt_pp)%y=yllcorner+((2*N-i)*delta_y/2)
    end do
    pp%ShapeType=3
    pp%numPoints=n_pnt

    call ScriviPolyline(pp)
    call Add_Record(db) 
    call Set_Field(db,'id_rdl',rd_net(cnt_el)%id_rdl)
    call Set_Field(db,'length',rd_net(cnt_el)%length)
    call Set_Field(db,'Zmean',rd_net(cnt_el)%Zmean)
    call Set_Field(db,'nrdpt_down',rd_net(cnt_el)%nrdpt_down)
    call Set_Field(db,'Zmean_down',rd_net(cnt_el)%Zmean_down)
    if (rd_net(cnt_el)%Zmean_down > 0_RSP) then
        call Set_Field(db,'Z_diff',rd_net(cnt_el)%Zmean-rd_net(cnt_el)%Zmean_down)
    else
        call Set_Field(db,'Z_diff',0_RSP)
    end if
    call Set_Field(db,'A_in',(rd_pt( rd_net(cnt_el)%id_pnts(1)%id_pnt )%A_in+1)*delta_x*delta_y ) 
    call Set_Field(db,'A_in_min',(rd_pt( rd_net(cnt_el)%id_pnts(1)%id_pnt )%A_in_min+1)*delta_x*delta_y )  
    call Set_Field(db,'jun_el',rd_net(cnt_el)%jun_el)
    ! call Set_Field(db,'hso',rd_net(cnt_el)%hso)  
    
    call Scrivi_Record(db)
    
    deallocate(pp%Points)
    
    perc=real(cnt_el)/real(n_rdnet)
    if (floor(perc*100) >= cnt_perc) then
       write(6,'(a,i6,a)') ''//achar(27)//'[38;2;253;252;187m ',int(cnt_perc),'% completed'//achar(27)//'[0m'
       cnt_perc=cnt_perc+step       
    end if
    
    end if   
end do

call ChiudiScrittura()
call CloseDBf(db) 
end if

end if ! if (bas_flp == 0) then


!-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-
! if (bas_flp == 1 .or. bas_flp == 2) then
if (bas_flp >= 1) then

! To trace ridge network as breaklines in flood plane 

! Per tracciare ridge network sotto particolari condizioni da usare in pianura o per il test_endo
! Per tracciare ridge network che partono dalle biforcazioni o dalle selle di uscita dei bacini endoreici
! vedi blocco sopra (case (0))

if (rdnet_save == 1_ISP) then
    write(6,*) 'writing file ridge_net.shp'
    
    nomeSHP='ridge_net'
    
    call IniziaScrittura(nomeSHP,3) ! 3 Polyline
    
    call ResetCampi()
    call SetCampo('id_rdl','N',10,0)
    call SetCampo('length','F',18,2)
    call SetCampo('Zmean','F',15,2)
    call SetCampo('slope','F',15,6)
    call SetCampo('loc_slope','F',15,6)
    call SetCampo('nrdpt_down','N',10,0)
    call SetCampo('Zmean_down','F',15,2)
    call SetCampo('Z_diff','F',15,2)
    
    if (.not. CreaFileDb(trim(nomeSHP)//".DBF") ) STOP "Fallito creadb"
    
    call InitDbf(TRIM(nomeSHP)//".DBF", db, ConsentiScrittura= .TRUE.)
    
    cnt_perc=10_ISP
    do cnt_el=1,n_rdnet
        if (rd_net(cnt_el)%Zmean-rd_net(cnt_el)%Zmean_down >= height_th .and. rd_net(cnt_el)%nrdpt_down >= A_th*4/(delta_x*delta_y)) then
           n_pnt=rd_net(cnt_el)%nel
           allocate(pp%Points(n_pnt))
           do cnt_pnt=1,n_pnt
              i=rd_pt(rd_net(cnt_el)%id_pnts(cnt_pnt)%id_pnt)%i
              j=rd_pt(rd_net(cnt_el)%id_pnts(cnt_pnt)%id_pnt)%j
              pp%Points(cnt_pnt)%x=xllcorner+(j*delta_x/2)
              pp%Points(cnt_pnt)%y=yllcorner+((2*N-i)*delta_y/2)
           end do
           pp%ShapeType=3
           pp%numPoints=n_pnt
           call ScriviPolyline(pp)
           call Add_Record(db) 
           call Set_Field(db,'id_rdl',rd_net(cnt_el)%id_rdl)
           call Set_Field(db,'length',rd_net(cnt_el)%length)
           call Set_Field(db,'Zmean',rd_net(cnt_el)%Zmean)
           call Set_Field(db,'slope',rd_net(cnt_el)%slope)
           call Set_Field(db,'loc_slope',rd_net(cnt_el)%max_loc_slope)
           call Set_Field(db,'nrdpt_down',rd_net(cnt_el)%nrdpt_down)
           call Set_Field(db,'Zmean_down',rd_net(cnt_el)%Zmean_down)
           if (rd_net(cnt_el)%Zmean_down > 0_RSP) then
              call Set_Field(db,'Z_diff',rd_net(cnt_el)%Zmean-rd_net(cnt_el)%Zmean_down)
           else
              call Set_Field(db,'Z_diff',0_RSP)
           end if
           call Scrivi_Record(db)
           deallocate(pp%Points)
    
           perc=real(cnt_el)/real(n_rdnet)
           if (floor(perc*100) >= cnt_perc) then
              write(6,'(a,i6,a)') ''//achar(27)//'[38;2;253;252;187m ',int(cnt_perc),'% completed'//achar(27)//'[0m'
              cnt_perc=cnt_perc+step       
           end if
        
        end if
    end do
    
    call ChiudiScrittura()
    call CloseDBf(db) 
end if

end if ! if (bas_flp == 1) then


!---------------------------------------------------------------------
case (9)  ! THALWEG NETWORK single elements
! if drnet_save == 1_ISP only thalweg_net.shp is saved
! if drnet_save == 2_ISP only thalweg_net.bin is saved
! if drnet_save == 3_ISP thalweg_net.shp and thalweg_net.bin are saved
! if drnet_save == 4_ISP only thalweg_net_se.shp is saved  
if (drnet_save == 4_ISP) then
    write(6,*) 'writing file thalweg_net_se.shp'
    
    nomeSHP='thalweg_net_se'
    
    call IniziaScrittura(nomeSHP,3) ! 3 Polyline
    
    call ResetCampi()
    call SetCampo('id_ch','N',10,0)
    !call SetCampo('id_start','N',10,0)
    !call SetCampo('id_end','N',10,0)
    !call SetCampo('length','F',15,2)
    !call SetCampo('id_ch_out','N',10,0)
    ! call SetCampo('flag_tmp','N',10,0)
    !call SetCampo('id_ch_main','N',10,0)
    ! call SetCampo('nc_out_ci','N',20,0)
    call SetCampo('A_out','F',15,2)
    call SetCampo('hso','N',10,0)
    
    !call SetCampo('n_jun','N',10,0)
    !call SetCampo('id_endo','N',10,0)
    
    if (.not. CreaFileDb(trim(nomeSHP)//".DBF") ) STOP "Fallito creadb"
    
    call InitDbf(TRIM(nomeSHP)//".DBF", db, ConsentiScrittura= .TRUE.)
    
    cnt_perc=10_ISP
    
    do cnt_el=1,n_drnet
      
        ! Per le simulazioni
        if (dr_net(cnt_el)%hso >= hso_th) then ! 
        ! if (dr_net(cnt_el)%length >= length_th) then  ! sostituita da quella sopra il 30/06/22
        
        n_pnt=dr_net(cnt_el)%nel
        
        !if (ncell_th > 0) then
        do cnt_pnt=1,n_pnt-1
          if (dr_pt( dr_net(cnt_el)%id_pnts(cnt_pnt)%id_pnt )%A_in+1_ISP >= ncell_th) then
            allocate(pp%Points(2)) 
            i=dr_pt(dr_net(cnt_el)%id_pnts(cnt_pnt)%id_pnt)%i
            j=dr_pt(dr_net(cnt_el)%id_pnts(cnt_pnt)%id_pnt)%j
            pp%Points(1)%x=xllcorner+(j*delta_x)-delta_x/2
            pp%Points(1)%y=yllcorner+((N-i)*delta_y)+delta_y/2
            i=dr_pt(dr_net(cnt_el)%id_pnts(cnt_pnt+1)%id_pnt)%i
            j=dr_pt(dr_net(cnt_el)%id_pnts(cnt_pnt+1)%id_pnt)%j
            pp%Points(2)%x=xllcorner+(j*delta_x)-delta_x/2
            pp%Points(2)%y=yllcorner+((N-i)*delta_y)+delta_y/2

            pp%ShapeType=3
            !pp%numPoints=n_pnt
            pp%numPoints=2
            call ScriviPolyline(pp)
            call Add_Record(db) 
            call Set_Field(db,'id_ch',dr_net(cnt_el)%id_ch)
            !call Set_Field(db,'id_start',dr_net(cnt_el)%id_start_pt) 
            !call Set_Field(db,'id_end',dr_net(cnt_el)%id_end_pt)               
            !call Set_Field(db,'length',dr_net(cnt_el)%length)  
            !call Set_Field(db,'id_ch_out',dr_net(cnt_el)%id_ch_out)  
            ! call Set_Field(db,'flag_tmp',dr_net(cnt_el)%n_jun)
            !call Set_Field(db,'id_ch_main',dr_net(cnt_el)%id_path(dr_net(cnt_el)%n_path))   !  CORRETTO 
            ! call Set_Field(db,'A_out_ci',(dr_pt( dr_net(cnt_el)%id_pnts(n_pnt-n_pnt_A_th+1)%id_pnt )%A_in+1)*delta_x*delta_y ) 
            ! call Set_Field(db,'nc_out_ci',dr_pt( dr_net(cnt_el)%id_pnts(n_pnt-n_pnt_A_th+1_ISP)%id_pnt )%A_in+1_ISP) 
            call Set_Field(db,'A_out',dr_pt( dr_net(cnt_el)%id_pnts(cnt_pnt)%id_pnt )%A_in*delta_x*delta_y ) 
            call Set_Field(db,'hso',dr_net(cnt_el)%hso)
            !call Set_Field(db,'n_jun',dr_net(cnt_el)%n_jun) 
            !call Set_Field(db,'id_endo',dr_net(cnt_el)%id_endo) 
            call Scrivi_Record(db)
            deallocate(pp%Points)
          end if
        end do  ! do cnt_pnt=1,n_pnt-1
        !end if   ! if (ncell_th > 0) then
        end if   ! if (dr_net(cnt_el)%hso >= hso_th) then

        perc=real(cnt_el)/real(n_drnet)
        if (floor(perc*100) >= cnt_perc) then
           write(6,'(a,i6,a)') ''//achar(27)//'[38;2;253;252;187m ',int(cnt_perc),'% completed'//achar(27)//'[0m'
           cnt_perc=cnt_perc+step       
        end if
    end do  ! do cnt_el=1,n_drnet

    call ChiudiScrittura()
    call CloseDBf(db) 

end if  ! if (drnet_save == 4_ISP) then
        
!---------------------------------------------------------------------
case (10)  ! RIDGE NETWORK single elements

    !-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-
    if (bas_flp == 0) then
    
    ! To trace ridge netowork in natural river basins    
    ! Per tracciare ridge network che partono dalle biforcazioni o dalle selle di uscita dei bacini endoreici
    ! per tracciare ridge network in zone di pianura o nel test_endo vedi blocco sotto (case (1))
    
    !goto 1875
    ! if rdnet_save == 1_ISP only ridge_net.shp is saved
    ! if rdnet_save == 2_ISP  ridge_net.shp and ridge_net_se.shp are saved  
    if (rdnet_save == 2_ISP) then
    write(6,*) 'writing file ridge_net_se.shp'
    
    nomeSHP='ridge_net_se'
    
    call IniziaScrittura(nomeSHP,3) ! 3 Polyline
    
    call ResetCampi()
    ! call SetCampo('id_rdl','N',10,0)
    ! call SetCampo('length','F',18,2)
    ! call SetCampo('Zmean','F',15,2)
    ! call SetCampo('nrdpt_down','N',10,0)
    ! call SetCampo('Zmean_down','F',15,2)
    ! call SetCampo('Z_diff','F',15,2)
    ! call SetCampo('A_in','F',15,2)
    ! call SetCampo('A_in_min','F',15,2)
    ! call SetCampo('jun_el','N',10,0)
    call SetCampo('A_spread','F',15,2)
    ! call SetCampo('hso','N',10,0)
    
    if (.not. CreaFileDb(trim(nomeSHP)//".DBF") ) STOP "Fallito creadb"
    
    call InitDbf(TRIM(nomeSHP)//".DBF", db, ConsentiScrittura= .TRUE.)
    
    cnt_perc=10_ISP
    do cnt_el=1,n_rdnet  
        if (rd_net(cnt_el)%jun_el > 0_ISP) then ! questo è quello ORIGINALE per delineare solo i bacini   
        do cnt_pnt=rd_net(cnt_el)%jun_el,rd_net(cnt_el)%nel-1 
            allocate(pp%Points(2))     
            i=rd_pt(rd_net(cnt_el)%id_pnts(cnt_pnt)%id_pnt)%i
            j=rd_pt(rd_net(cnt_el)%id_pnts(cnt_pnt)%id_pnt)%j       
            pp%Points(1)%x=xllcorner+(j*delta_x/2)
            pp%Points(1)%y=yllcorner+((2*N-i)*delta_y/2)
            i=rd_pt(rd_net(cnt_el)%id_pnts(cnt_pnt+1)%id_pnt)%i
            j=rd_pt(rd_net(cnt_el)%id_pnts(cnt_pnt+1)%id_pnt)%j       
            pp%Points(2)%x=xllcorner+(j*delta_x/2)
            pp%Points(2)%y=yllcorner+((2*N-i)*delta_y/2)
       
           pp%ShapeType=3
           pp%numPoints=2
           call ScriviPolyline(pp)
           call Add_Record(db) 
        ! call Set_Field(db,'id_rdl',rd_net(cnt_el)%id_rdl)
        ! call Set_Field(db,'length',rd_net(cnt_el)%length)
        ! call Set_Field(db,'Zmean',rd_net(cnt_el)%Zmean)
        ! call Set_Field(db,'nrdpt_down',rd_net(cnt_el)%nrdpt_down)
        ! call Set_Field(db,'Zmean_down',rd_net(cnt_el)%Zmean_down)
        ! if (rd_net(cnt_el)%Zmean_down > 0_RSP) then
        !     call Set_Field(db,'Z_diff',rd_net(cnt_el)%Zmean-rd_net(cnt_el)%Zmean_down)
        ! else
        !     call Set_Field(db,'Z_diff',0_RSP)
        ! end if
        ! call Set_Field(db,'A_in',(rd_pt( rd_net(cnt_el)%id_pnts(1)%id_pnt )%A_in+1)*delta_x*delta_y ) 
        ! call Set_Field(db,'A_in_min',(rd_pt( rd_net(cnt_el)%id_pnts(1)%id_pnt )%A_in_min+1)*delta_x*delta_y )  
        ! call Set_Field(db,'jun_el',rd_net(cnt_el)%jun_el)
        ! call Set_Field(db,'hso',rd_net(cnt_el)%hso) 
           A_last=(1_RSP/real(rd_pt( rd_net(cnt_el)%id_pnts(cnt_pnt+1)%id_pnt )%n_jun))*delta_x*delta_y
           A_spread=((rd_pt( rd_net(cnt_el)%id_pnts(cnt_pnt)%id_pnt )%n_ptsa*0.5*delta_x*delta_y)+A_last )
           call Set_Field(db,'A_spread',A_spread)
           call Scrivi_Record(db)
           deallocate(pp%Points)
        end do

        perc=real(cnt_el)/real(n_rdnet)
        if (floor(perc*100) >= cnt_perc) then
           write(6,'(a,i6,a)') ''//achar(27)//'[38;2;253;252;187m ',int(cnt_perc),'% completed'//achar(27)//'[0m'
           cnt_perc=cnt_perc+step       
        end if
        
        end if   
    end do
    
    call ChiudiScrittura()
    call CloseDBf(db) 
    end if
    
    end if ! if (bas_flp == 0) then    
    


!---------------------------------------------------------------------
case default
    write(6,*) "unexpected case in ridge netowork shapefile saving  (shapeout.f90)"
end select

call cpu_time(finish_time)
elapsed_time=finish_time-start_time
hours=elapsed_time/sph
minutes=mod(elapsed_time, sph)/ms
seconds=mod(minutes*ms, ms)
if (seconds < 1) then
write(6,'(a,i4,a1,i3,a1,f6.2,a)') ''//achar(27)//'[38;2;13;217;253m elapsed time :', int(hours),'h',int(minutes), &
      'm',seconds,'s'//achar(27)//'[0m'
end if

end subroutine shapeout
