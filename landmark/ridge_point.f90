!-----------------------------------------------------------------------------
!
! RIDGE POINT
!
! The subroutine Ridge Point define the relationship between ridge points
! as they are ready to be used to extract an ordered ridge network
!
!-----------------------------------------------------------------------------

subroutine ridge_point

use pnt_net

implicit none

integer (kind=ISP) :: rr, cr, ir, ic, rr2, cr2, rr_sdl, cr_sdl, rr4, cr4
integer (kind=ISP) :: irr1, icc1, irr2, icc2
integer (kind=ISP) :: cnt_rdpt, cnt_el, nen, cnt_sdl, cnt_nen1, cnt_nen2, id_tmp, cnt_el2, cnt_pt
integer (kind=ISP) :: id2_ne, cnt, cnt_el3, n_rdpnt_old, id_org, cnt_sdl_2pt
integer (kind=ISP), pointer :: irs, id_ne, id_ne2, tmp_neigh
real (kind=RSP) :: d

type(aop_pnt), dimension(:), pointer :: taonp  ! tmporary array of pointer to neighbours 
type(aop_pnt), dimension(:), pointer :: tmp_neigh1, tmp_neigh2, tmp_elab, tmp_elab1, tmp_elab2

interface
  subroutine md(pos1,pos2,mutdist)
  use pnt_net
  implicit none
  integer (kind=ISP), pointer, intent(in) :: pos1, pos2
  real (kind=RSP), intent(out) :: mutdist
  end subroutine md
end interface

call cpu_time(start_time)
call date_and_time(values = dt_start)

WRITE(6,*) 'size(mat_id)',size(mat_id,1),size(mat_id,2)
WRITE(6,*) 'size(rd_pt)',size(rd_pt) 

!open(70,file='mat_id.dat',status='unknown')


n_rdpnt_old=n_rdpnt

do cnt_rdpt=1,n_rdpnt
    rr=rd_pt(cnt_rdpt)%i
    cr=rd_pt(cnt_rdpt)%j
    nen=0       
    allocate(taonp(8)) ! nax number of neighbouring ridge points

! CARDINAL POINTS
    !-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.
    ! .  o  .   -1
    ! .  +  .   rr
    ! .  o  .   +1
    !
    ! -1 cr +1
    ic=cr
    do ir=rr-1,rr+1,2
        if (ir < 1 .or. ir > N*2-1) then
           goto 1875
        end if
       if (.not.associated(mat_id(ir,ic)%id_pnt)) then
          goto 1875
       end if
       if (associated(mat_id(ir,ic)%id_pnt,rd_pt(mat_id(ir,ic)%id_pnt)%id_pnt)) then
         nen=nen+1        
         taonp(nen)%id_pnt => mat_id(ir,ic)%id_pnt           
        end if
        1875 continue
    end do

    !-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.
    ! .  .  .   -1
    ! o  +  o   rr
    ! .  .  .   +1
    !
    ! -1 cr +1
    ir=rr
    do ic=cr-1,cr+1,2

        if (ic < 1 .or. ic > M*2-1) then
          goto 2045
        end if
       if (.not.associated(mat_id(ir,ic)%id_pnt)) then
         goto 2045
       end if
       if (associated(mat_id(ir,ic)%id_pnt,rd_pt(mat_id(ir,ic)%id_pnt)%id_pnt)) then
         nen=nen+1          
         taonp(nen)%id_pnt => mat_id(ir,ic)%id_pnt
       end if
        2045 continue
    end do

! DIAGONAL POINTS
    !-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.
    ! .  .  .   -1
    ! #  +  .   rr
    ! o  #  .   +1 ir
    !
    !-1 cr +1    
    ir=rr+1
    ic=cr-1
    if (ir >= 1 .and. ir <= N*2-1 .and. ic >= 1 .and. ic <= M*2-1) then
      if (associated(mat_id(ir,ic)%id_pnt) .and. associated(mat_id(ir,cr)%id_pnt) .and. associated(mat_id(rr,ic)%id_pnt)) then
        if (associated(mat_id(ir,ic)%id_pnt,rd_pt(mat_id(ir,ic)%id_pnt)%id_pnt)) then         
           if(associated(mat_id(ir,cr)%id_pnt,rd_pt(mat_id(ir,cr)%id_pnt)%id_pnt) .or. &
                associated(mat_id(rr,ic)%id_pnt,rd_pt(mat_id(rr,ic)%id_pnt)%id_pnt)) then 
                  ! vuol dire che in uno dei due angoli del quadrato c'è un altro ridge point per cui verrebbe una diagonale che taglia l'angolo retto    
                  ! No need to trace diagonal segment
                  continue    
           else
             if (associated(mat_id(ir,cr)%id_pnt,dr_pt(mat_id(ir,cr)%id_pnt)%id_pnt) .and. & 
                .not.associated(mat_id(rr,ic)%id_pnt,rd_pt(mat_id(rr,ic)%id_pnt)%id_pnt)) then 
                irr1=ir-2*(ir-rr)
                icc1=cr-2*(cr-ic)
                irr2=ir
                icc2=cr
             end if
             if (associated(mat_id(rr,ic)%id_pnt,dr_pt(mat_id(rr,ic)%id_pnt)%id_pnt) .and. &
                 .not.associated(mat_id(ir,cr)%id_pnt,rd_pt(mat_id(ir,cr)%id_pnt)%id_pnt)) then 
                irr1=rr+2*(ir-rr)
                icc1=ic+2*(cr-ic)
                irr2=rr
                icc2=ic
             end if   
             ! con quello sopra si eliminano alcuni punti obliqui di bordo, con quello sotto no. Non so però se ci siano controindicazioni che
             ! renderebbero accettabile trascurare alcuni punti vicino al bordo
             if (irr1 > 0 .and. irr1 <= N*2-1 .and. icc1 > 0 .and. icc1 <= M*2-1) then
               if (associated(mat_id(irr1,icc1)%id_pnt) .and. associated(mat_id(irr2,icc2)%id_pnt)) then 
                if (.not.associated(mat_id(irr1,icc1)%id_pnt,rd_pt(mat_id(irr1,icc1)%id_pnt)%id_pnt)) then 
                  if (dr_pt(mat_id(irr1,icc1)%id_pnt)%fldir /= dr_pt(mat_id(irr2,icc2)%id_pnt)%id_pnt .and. &
                      dr_pt(mat_id(irr2,icc2)%id_pnt)%fldir /= dr_pt(mat_id(irr1,icc1)%id_pnt)%id_pnt) then               
                    nen=nen+1
                    taonp(nen)%id_pnt => mat_id(ir,ic)%id_pnt
                  end if
                end if
               end if
             end if
           end if         
        end if
      end if         
    end if 
    
    !-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.
    ! .  .  .   -1
    ! .  +  #   rr
    ! .  #  o   +1
    !
    ! -1 cr +1
    ir=rr+1
    ic=cr+1
    if (ir >= 1 .and. ir <= N*2-1 .and. ic >= 1 .and. ic <= M*2-1) then 
      if (associated(mat_id(ir,ic)%id_pnt) .and. associated(mat_id(ir,cr)%id_pnt) .and. associated(mat_id(rr,ic)%id_pnt)) then
        if (associated(mat_id(ir,ic)%id_pnt,rd_pt(mat_id(ir,ic)%id_pnt)%id_pnt)) then                    
           if(associated(mat_id(ir,cr)%id_pnt,rd_pt(mat_id(ir,cr)%id_pnt)%id_pnt) .or. &
                associated(mat_id(rr,ic)%id_pnt,rd_pt(mat_id(rr,ic)%id_pnt)%id_pnt)) then                      
               ! No need to trace diagonal segment
              continue      
           else
             if (associated(mat_id(ir,cr)%id_pnt,dr_pt(mat_id(ir,cr)%id_pnt)%id_pnt) .and. & 
                .not.associated(mat_id(rr,ic)%id_pnt,rd_pt(mat_id(rr,ic)%id_pnt)%id_pnt)) then 
                irr1=ir-2*(ir-rr)
                icc1=cr-2*(cr-ic)
                irr2=ir
                icc2=cr
              end if
              if (associated(mat_id(rr,ic)%id_pnt,dr_pt(mat_id(rr,ic)%id_pnt)%id_pnt) .and. & 
                  .not.associated(mat_id(ir,cr)%id_pnt,rd_pt(mat_id(ir,cr)%id_pnt)%id_pnt)) then                    
                irr1=rr+2*(ir-rr)
                icc1=ic+2*(cr-ic)
                irr2=rr
                icc2=ic
              end if  
              ! con quello sopra si eliminano alcuni punti obliqui di bordo, con quello sotto no. Non so però se ci siano controindicazioni che
              ! renderebbero accettabile trascurare alcuni punti vicino al bordo
              if (irr1 > 0 .and. irr1 <= N*2-1 .and. icc1 > 0 .and. icc1 <= M*2-1) then
               if (associated(mat_id(irr1,icc1)%id_pnt) .and. associated(mat_id(irr2,icc2)%id_pnt)) then             
                 if (.not.associated(mat_id(irr1,icc1)%id_pnt,rd_pt(mat_id(irr1,icc1)%id_pnt)%id_pnt)) then 
                    if (dr_pt(mat_id(irr1,icc1)%id_pnt)%fldir /= dr_pt(mat_id(irr2,icc2)%id_pnt)%id_pnt .and. &
                          dr_pt(mat_id(irr2,icc2)%id_pnt)%fldir /= dr_pt(mat_id(irr1,icc1)%id_pnt)%id_pnt) then               
                       nen=nen+1;
                       taonp(nen)%id_pnt => mat_id(ir,ic)%id_pnt
                    end if
                 end if
               end if
              end if
           end if         
        end if
      end if         
    end if 

    !-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.
    ! .  #  0   -1
    ! .  +  #   rr
    ! .  .  .   +1
    !
    ! -1 cr +1
    ir=rr-1
    ic=cr+1
    if (ir >= 1 .and. ir <= N*2-1 .and. ic >= 1 .and. ic <= M*2-1) then
      if (associated(mat_id(ir,ic)%id_pnt) .and. associated(mat_id(ir,cr)%id_pnt) .and. associated(mat_id(rr,ic)%id_pnt)) then          
        if (associated(mat_id(ir,ic)%id_pnt,rd_pt(mat_id(ir,ic)%id_pnt)%id_pnt)) then         
           if(associated(mat_id(ir,cr)%id_pnt,rd_pt(mat_id(ir,cr)%id_pnt)%id_pnt) .or. &
                associated(mat_id(rr,ic)%id_pnt,rd_pt(mat_id(rr,ic)%id_pnt)%id_pnt)) then 
              ! No need to trace diagonal segment     
              continue      
           else
             if (associated(mat_id(ir,cr)%id_pnt,dr_pt(mat_id(ir,cr)%id_pnt)%id_pnt) .and. & 
                .not.associated(mat_id(rr,ic)%id_pnt,rd_pt(mat_id(rr,ic)%id_pnt)%id_pnt)) then 
                irr1=ir-2*(ir-rr)
                icc1=cr-2*(cr-ic)
                irr2=ir
                icc2=cr
             end if
             if (associated(mat_id(rr,ic)%id_pnt,dr_pt(mat_id(rr,ic)%id_pnt)%id_pnt) .and. & 
                 .not.associated(mat_id(ir,cr)%id_pnt,rd_pt(mat_id(ir,cr)%id_pnt)%id_pnt)) then
                irr1=rr+2*(ir-rr)
                icc1=ic+2*(cr-ic)
                irr2=rr
                icc2=ic
             end if    
             ! con quello sopra si eliminano alcuni punti obliqui di bordo, con quello sotto no. Non so però se ci siano controindicazioni che
             ! renderebbero accettabile trascurare alcuni punti vicino al bordo
             if (irr1 > 0 .and. irr1 <= N*2-1 .and. icc1 > 0 .and. icc1 <= M*2-1) then
               if (associated(mat_id(irr1,icc1)%id_pnt) .and. associated(mat_id(irr2,icc2)%id_pnt)) then             
                 if (.not.associated(mat_id(irr1,icc1)%id_pnt,rd_pt(mat_id(irr1,icc1)%id_pnt)%id_pnt)) then 
                   if (dr_pt(mat_id(irr1,icc1)%id_pnt)%fldir /= dr_pt(mat_id(irr2,icc2)%id_pnt)%id_pnt .and. &
                    dr_pt(mat_id(irr2,icc2)%id_pnt)%fldir /= dr_pt(mat_id(irr1,icc1)%id_pnt)%id_pnt) then                
                    nen=nen+1
                    taonp(nen)%id_pnt => mat_id(ir,ic)%id_pnt
                   end if
                 end if
               end if
             end if
           end if         
        end if
      end if         
    end if 

    !-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.
    ! o  #  .   -1
    ! #  +  .   rr
    ! .  .  .   +1
    !
    ! -1 cr +1
    ir=rr-1
    ic=cr-1 
    if (ir >= 1 .and. ir <= N*2-1 .and. ic >= 1 .and. ic <= M*2-1) then
      if (associated(mat_id(ir,ic)%id_pnt) .and. associated(mat_id(ir,cr)%id_pnt) .and. associated(mat_id(rr,ic)%id_pnt)) then 
         if (associated(mat_id(ir,ic)%id_pnt,rd_pt(mat_id(ir,ic)%id_pnt)%id_pnt)) then         
           if(associated(mat_id(ir,cr)%id_pnt,rd_pt(mat_id(ir,cr)%id_pnt)%id_pnt) .or. &
                associated(mat_id(rr,ic)%id_pnt,rd_pt(mat_id(rr,ic)%id_pnt)%id_pnt)) then 
               ! No need to trace diagonal segment
             continue       
           else
             if (associated(mat_id(ir,cr)%id_pnt,dr_pt(mat_id(ir,cr)%id_pnt)%id_pnt) .and. & 
                   .not.associated(mat_id(rr,ic)%id_pnt,rd_pt(mat_id(rr,ic)%id_pnt)%id_pnt)) then 
               irr1=ir-2*(ir-rr)
               icc1=cr-2*(cr-ic)
               irr2=ir
               icc2=cr
             end if
             if (associated(mat_id(rr,ic)%id_pnt,dr_pt(mat_id(rr,ic)%id_pnt)%id_pnt) .and. & 
                   .not.associated(mat_id(ir,cr)%id_pnt,rd_pt(mat_id(ir,cr)%id_pnt)%id_pnt)) then
              irr1=rr+2*(ir-rr)
              icc1=ic+2*(cr-ic)
              irr2=rr
              icc2=ic
             end if                 
             !if (irr > 0 .and. irr < N*2-1 .and. icc > 0 .and. icc < M*2-1) then   
             ! con quello sopra si eliminano alcuni punti obliqui di bordo, con quello sotto no. Non so però se ci siano controindicazioni che
             ! renderebbero accettabile trascurare alcuni punti vicino al bordo
             if (irr1 > 0 .and. irr1 <= N*2-1 .and. icc1 > 0 .and. icc1 <= M*2-1) then             
               if (associated(mat_id(irr1,icc1)%id_pnt) .and. associated(mat_id(irr2,icc2)%id_pnt)) then
                 if (.not.associated(mat_id(irr1,icc1)%id_pnt,rd_pt(mat_id(irr1,icc1)%id_pnt)%id_pnt)) then 
                   if (dr_pt(mat_id(irr1,icc1)%id_pnt)%fldir /= dr_pt(mat_id(irr2,icc2)%id_pnt)%id_pnt .and. &
                    dr_pt(mat_id(irr2,icc2)%id_pnt)%fldir /= dr_pt(mat_id(irr1,icc1)%id_pnt)%id_pnt) then               
                    nen=nen+1
                    taonp(nen)%id_pnt => mat_id(ir,ic)%id_pnt
                   end if  
                  end if
               end if
             end if
           end if         
        end if 
      end if        
    end if 
    rd_pt(cnt_rdpt)%nen=nen

    allocate(rd_pt(cnt_rdpt)%id_neigh(nen))

    do cnt_el=1,nen
        rd_pt(cnt_rdpt)%id_neigh(cnt_el)%id_pnt => taonp(cnt_el)%id_pnt
    end do
    deallocate(taonp)
         
end do

do cnt_sdl=1,n_sdlpt
   irs => sdl_pt(cnt_sdl)%id_rdpt
   if (rd_pt(irs)%md == infin .and. associated(rd_pt(irs)%id_sdl)) then  ! DA CANC SE FUNZIONA SOTTO
     if (associated(sdl_pt(cnt_sdl)%id_cis_endo)) then
        ! con la versione 2.8 elimino i collegamenti tra selle vicine che
        ! possono dare dei problemi. Indipendentemente dal numero di
        ! collegamenti già esistenti:
        cnt_nen1=0
        allocate(tmp_neigh1(rd_pt(irs)%nen))
        do cnt_el=1,rd_pt(irs)%nen
          id_ne => rd_pt(irs)%id_neigh(cnt_el)%id_pnt
          if (rd_pt(id_ne)%md == infin .and. associated(rd_pt(id_ne)%id_sdl)) then 
            if (associated(sdl_pt(rd_pt(id_ne)%id_sdl)%id_cis_endo)) then 
            ! it means that the neighbor point is a saddle point too
            ! the reference to the neighbor saddle in the current saddle is deleted
             cnt_nen2=0
             allocate(tmp_neigh2(rd_pt(id_ne)%nen))
            ! reference to the current saddle in the neighbor saddle deleted
             do id_tmp=1,rd_pt(id_ne)%nen
                if (rd_pt(id_ne)%id_neigh(id_tmp)%id_pnt/=irs) then
                   cnt_nen2=cnt_nen2+1
                   tmp_neigh2(cnt_nen2)%id_pnt => rd_pt(id_ne)%id_neigh(id_tmp)%id_pnt
                end if
             end do
             rd_pt(id_ne)%nen=cnt_nen2
             deallocate(rd_pt(id_ne)%id_neigh)
             allocate(rd_pt(id_ne)%id_neigh(cnt_nen2))
             do id_tmp=1,cnt_nen2
                rd_pt(id_ne)%id_neigh(id_tmp)%id_pnt => tmp_neigh2(id_tmp)%id_pnt
             end do
             deallocate(tmp_neigh2)
            else
               cnt_nen1=cnt_nen1+1
               tmp_neigh1(cnt_nen1)%id_pnt => rd_pt(irs)%id_neigh(cnt_el)%id_pnt
            end if          
         else           
              cnt_nen1=cnt_nen1+1
              tmp_neigh1(cnt_nen1)%id_pnt => rd_pt(irs)%id_neigh(cnt_el)%id_pnt
          end if 
        end do
        rd_pt(irs)%nen=cnt_nen1
        deallocate(rd_pt(irs)%id_neigh)
        allocate(rd_pt(irs)%id_neigh(cnt_nen1))
        do cnt_el=1,cnt_nen1
          rd_pt(irs)%id_neigh(cnt_el)%id_pnt => tmp_neigh1(cnt_el)%id_pnt
        end do
        deallocate(tmp_neigh1)
      end if
   end if
end do

cnt_sdl_2pt=0


do cnt_sdl=1,n_sdlpt
   ! splitting endorheic saddle points in two different coincident points
   ! with one neighbor   
   irs => sdl_pt(cnt_sdl)%id_rdpt
   if (rd_pt(irs)%nen > 0) then      
      if (rd_pt(irs)%md >= infin-1 .and. associated(sdl_pt(cnt_sdl)%id_cis_endo)) then
      ! l' if sotto è stato aggiunto nella versione 2.6 per tenere conto
       ! delle selle con più di due punti vicini che devono essere
       ! semplificate lasciando solo due punti e quelli in esubero
       ! collegandoli ai contigui
       !     o                   o         Oppure una qualsiasi delle
       !     |                 /           altre combinazioni simili
       !  o--o--o    ----->   o--o--o
       !     |                     /
       !     o                   o
        if (rd_pt(irs)%nen > 2) then
            ! Endorheic saddle with more than 2 neighbor points
         cnt_sdl_2pt=cnt_sdl_2pt+1
            allocate(tmp_elab(rd_pt(irs)%nen))
            do cnt_el=1,rd_pt(irs)%nen
               tmp_elab(cnt_el)%id_pnt => rd_pt(irs)%id_neigh(cnt_el)%id_pnt
            end do
            do cnt_el=1,rd_pt(irs)%nen    ! per sicurezza li faccio tutti
               if (associated(tmp_elab(cnt_el)%id_pnt)) then ! se l'ho già elaborato come secondo punto passo
                  id_ne => rd_pt(irs)%id_neigh(cnt_el)%id_pnt
                  rr=rd_pt(id_ne)%i
                  cr=rd_pt(id_ne)%j
                  do cnt_el2=1,rd_pt(irs)%nen ! looking for another neighbour where moving the segment
                     if (associated(tmp_elab(cnt_el2)%id_pnt)) then
                        id_ne2 => rd_pt(irs)%id_neigh(cnt_el2)%id_pnt
                        rr2=rd_pt(id_ne2)%i
                        cr2=rd_pt(id_ne2)%j
                        d=((rr-rr2)**2+(cr-cr2)**2)**0.5
                        ! se i due ridge_id2 sono uguali vuol dire che in mezzo ci passa il canale di uscita del bacino endoreico 
                        ! in alternativa 
                        rr_sdl=rd_pt(irs)%i
                        cr_sdl=rd_pt(irs)%j
                        rr4=rr_sdl-(rr_sdl-rr+rr_sdl-rr2)
                        cr4=cr_sdl-(cr_sdl-cr+cr_sdl-cr2)
                        if (d == 2**0.5)  then ! perchè la distanza deve essere radice di due e non 0.5*radice di 2? Se sono coordinate va bene
                           if (sdl_pt(cnt_sdl)%id_cis_endo == mat_id(rr4,cr4)%id_pnt .or. &   ! channel spilling from saddle 
                                 sdl_pt(cnt_sdl)%id_trans_out == mat_id(rr4,cr4)%id_pnt) then 
                              continue        
                           else   ! no channel between points (rr,cr) and (rr2,cr2)    
                              nullify(tmp_elab(cnt_el2)%id_pnt)                         
                              allocate(tmp_elab2(rd_pt(id_ne)%nen))
                              do cnt_el3=1,rd_pt(id_ne)%nen
                                 tmp_elab2(cnt_el3)%id_pnt => rd_pt(id_ne)%id_neigh(cnt_el3)%id_pnt
                              end do
                              rd_pt(id_ne)%nen=rd_pt(id_ne)%nen+1
                              deallocate(rd_pt(id_ne)%id_neigh)
                              allocate(rd_pt(id_ne)%id_neigh(rd_pt(id_ne)%nen))
                              do cnt_el3=1,rd_pt(id_ne)%nen-1
                                 rd_pt(id_ne)%id_neigh(cnt_el3)%id_pnt => tmp_elab2(cnt_el3)%id_pnt
                              end do
                              rd_pt(id_ne)%id_neigh(rd_pt(id_ne)%nen)%id_pnt => id_ne2
                              do id2_ne=1,rd_pt(id_ne2)%nen
                                 if (rd_pt(id_ne2)%id_neigh(id2_ne)%id_pnt == irs) then
                                    rd_pt(id_ne2)%id_neigh(id2_ne)%id_pnt => id_ne
                                 end if
                              end do
                              deallocate(tmp_elab2)
                           end if
                        end if
                     end if
                  end do
               end if  ! if (associated(tmp_elab(cnt_el)%id_pnt)) then
            end do  ! do cnt_el=1,rd_pt(irs)%nen
            cnt=0
            allocate(tmp_elab1(4))
            do cnt_el3=1,rd_pt(irs)%nen
               if (associated(tmp_elab(cnt_el3)%id_pnt)) then
                  cnt=cnt+1
                  tmp_elab1(cnt)%id_pnt => rd_pt(irs)%id_neigh(cnt_el3)%id_pnt
               end if
            end do
            rd_pt(irs)%nen=cnt
            do cnt_el3=1,cnt
               rd_pt(irs)%id_neigh(cnt)%id_pnt => tmp_elab1(cnt_el3)%id_pnt
            end do
            deallocate(tmp_elab)
            deallocate(tmp_elab1)
        end if! if (rd_pt(irs)%nen > 2) then

        !splitting all saddle, those with 2 neighbhour points and those just reduced                      
        do cnt_el=2,rd_pt(irs)%nen   
           n_rdpnt=n_rdpnt+1
           sdl_pt(cnt_sdl)%id_rdpt2=n_rdpnt
           rd_pt(n_rdpnt)%i=rd_pt(irs)%i
           rd_pt(n_rdpnt)%j=rd_pt(irs)%j
           rd_pt(n_rdpnt)%Z=rd_pt(irs)%Z
           rd_pt(n_rdpnt)%id_pnt=rd_pt(irs)%id_pnt 
           rd_pt(n_rdpnt)%md=rd_pt(irs)%md            
           rd_pt(n_rdpnt)%id_drpt1 => rd_pt(irs)%id_drpt1
           rd_pt(n_rdpnt)%id_drpt2 => rd_pt(irs)%id_drpt2
           rd_pt(n_rdpnt)%nen=1           
           allocate(rd_pt(n_rdpnt)%id_neigh(1))
           rd_pt(n_rdpnt)%id_neigh(1)%id_pnt => rd_pt(irs)%id_neigh(cnt_el)%id_pnt
           rd_pt(n_rdpnt)%id_sdl => rd_pt(irs)%id_sdl
           allocate(rd_pt(n_rdpnt)%id_rdl(3_ISP))
        end do
        rd_pt(irs)%nen=1
        tmp_neigh => rd_pt(irs)%id_neigh(1)%id_pnt
        deallocate(rd_pt(irs)%id_neigh)
        allocate(rd_pt(irs)%id_neigh(1))
        rd_pt(irs)%id_neigh(1)%id_pnt => tmp_neigh
    end if  ! if (rd_pt(irs)%md == infin .and. associated(rd_pt(irs)%id_sdl)) then
   end if  ! if (rd_pt(irs)%nen > 0) then
 end do ! do cnt_sdl=1,n_sdlpt


! id correction
do cnt_rdpt=n_rdpnt_old+1,n_rdpnt
   do cnt_el=1,rd_pt(cnt_rdpt)%nen 
      id_ne => rd_pt(cnt_rdpt)%id_neigh(cnt_el)%id_pnt
         id_org=sdl_pt(rd_pt(cnt_rdpt)%id_sdl)%id_rdpt2
         id_ne2 => rd_pt(cnt_rdpt)%id_neigh(cnt_el)%id_pnt
         do cnt_el2=1,rd_pt(id_ne2)%nen
            if (rd_pt(id_ne2)%id_neigh(cnt_el2)%id_pnt == rd_pt(cnt_rdpt)%id_pnt) then
               rd_pt(cnt_rdpt)%id_pnt=sdl_pt(rd_pt(cnt_rdpt)%id_sdl)%id_rdpt2
               rd_pt(id_ne2)%id_neigh(cnt_el2)%id_pnt => rd_pt(cnt_rdpt)%id_pnt
            end if
         end do
   end do

end do

! WRITE(6,*)
! WRITE(6,*) 'prima thal_net_ss_length'
! WRITE(6,*) 'dr_pt(4035197)%ninf',dr_pt(4021072)%ninf
! WRITE(6,*) 'dr_pt(4035197)%A_in',dr_pt(4021072)%A_in
! WRITE(6,*) 'dr_pt(id_dr)%upl',dr_pt(4021072)%upl
! WRITE(6,*) 'dr_pt(id_dr)%id_endo',dr_pt(4021072)%id_endo
! if (associated(dr_pt(4021072)%id_ch)) then 
!    WRITE(6,*) 'dr_pt(4035197)%id_ch',dr_pt(4021072)%id_ch
! else
!   WRITE(6,*) 'dr_pt(4035197)%id_ch not associated' 
! end if
! if (associated(dr_pt(4021072)%fldir)) then 
!     WRITE(6,*) 'dr_pt(4035197)%fldir associated',dr_pt(4021072)%fldir
! else
!    WRITE(6,*) 'dr_pt(4035197)%fldir not associated' 
! end if
! if (associated(dr_pt(4021072)%fldir_ss)) then 
!     WRITE(6,*) 'dr_pt(4035197)%fldir_ss associated',dr_pt(4021072)%fldir_ss
! else
!    WRITE(6,*) 'dr_pt(4035197)%fldir_ss not associated' 
! end if 
! WRITE(6,*) ' fine prima thal_net_ss_length'   


! TEMPORANEO PER SALVARE THALWEG_NET SENZA LO SPILL
! ffss=1_ISP ! writing thalweg point if selected in the header
! call shapeout 
! ffss=2_ISP ! writing thalweg network if selected in the header
! call shapeout
! stop
! TEMPORANEO

write(6,*) ' '
write(6,*) ''//achar(27)//'[38;2;123;160;93mNested subroutines...'//achar(27)//'[0m'

select case(al)   
case (0_ISP)
   write(6,*) ' '
   write(6,*) ''//achar(27)//'[38;2;123;160;93mThalweg network endorheic saddle spill construction, area method...'//achar(27)//'[0m'
   call thal_net_ss_area  
   write(6,*) ''//achar(27)//'[38;2;123;160;93m...completed'//achar(27)//'[0m'
   write(6,*) ' '
case (1_ISP)
   write(6,*) ' '
   write(6,*) ''//achar(27)//'[38;2;123;160;93mThalweg network endorheic saddle spill construction, length method...'//achar(27)//'[0m'
   call thal_net_ss_length
   write(6,*) ''//achar(27)//'[38;2;123;160;93m...completed'//achar(27)//'[0m'
   write(6,*) ' '
case (2_ISP) 
   write(6,*) ' '
   write(6,*) ''//achar(27)//'[38;2;123;160;93mThalweg network endorheic saddle spill construction, Horton method...'//achar(27)//'[0m'
   call thal_net_hso_length
   write(6,*) ''//achar(27)//'[38;2;123;160;93m...completed'//achar(27)//'[0m'
   write(6,*) ' '
case default
   write(6,*) "unexpected case"
   stop
end select

! WRITE(6,*)
! WRITE(6,*) 'dopo thal_net_ss_length'
! ! WRITE(6,*) 'dr_pt(4035197)%ninf',dr_pt(4021072)%ninf
! WRITE(6,*) 'dr_pt(4035197)%A_in',dr_pt(4021072)%A_in
! WRITE(6,*) 'dr_pt(id_dr)%upl',dr_pt(4021072)%upl
! WRITE(6,*) 'dr_pt(id_dr)%id_endo',dr_pt(4021072)%id_endo
! if (associated(dr_pt(4035197)%id_ch)) then 
!    WRITE(6,*) 'dr_pt(4035197)%id_ch',dr_pt(4021072)%id_ch
! else
!   WRITE(6,*) 'dr_pt(4035197)%id_ch not associated' 
! end if
! if (associated(dr_pt(4021072)%fldir)) then 
!     WRITE(6,*) 'dr_pt(4035197)%fldir',dr_pt(4021072)%fldir
! else
!    WRITE(6,*) 'dr_pt(4035197)%fldir not associated' 
! end if
! if (associated(dr_pt(4021072)%fldir_ss)) then 
!     WRITE(6,*) 'dr_pt(4035197)%fldir_ss',dr_pt(4021072)%fldir_ss
! else
!    WRITE(6,*) 'dr_pt(4035197)%fldir_ss not associated' 
! end if 
! WRITE(6,*) ' fine dopo thal_net_ss_length'   

! TEMPORANEO
! ffss=1_ISP ! writing thalweg point if selected in the header
! call shapeout 
! ffss=2_ISP ! writing thalweg network if selected in the header
! call shapeout
! stop
! pause
! TEMPORANEO

write(6,*) ' '
write(6,*) ''//achar(27)//'[38;2;123;160;93mDownslope length endorheic saddle spill calculation...'//achar(27)//'[0m'
call dpl_ss
write(6,*) ''//achar(27)//'[38;2;123;160;93m...completed'//achar(27)//'[0m'
write(6,*) ' '


if (bas_flp == 0_ISP) then
   write(6,*) ' '
   write(6,*) ''//achar(27)//'[38;2;123;160;93mArea endorheic saddle spill calculation...'//achar(27)//'[0m'
   call a_endo
   write(6,*) ''//achar(27)//'[38;2;123;160;93m...completed'//achar(27)//'[0m'
   write(6,*) ' '
end if

if (bas_flp == 0_ISP) then
   write(6,*) ' '
   write(6,*) ''//achar(27)//'[38;2;123;160;93mArea Volume reservoir calculation...'//achar(27)//'[0m'
   call av_dam
   write(6,*) ''//achar(27)//'[38;2;123;160;93m...completed'//achar(27)//'[0m'
   write(6,*) ' '
end if

if (n_rs > 0_ISP) then
   write(6,*) ' '
   write(6,*) ''//achar(27)//'[38;2;123;160;93mUpslope River Sections Area dectection...'//achar(27)//'[0m'
   call a_rs
   write(6,*) ''//achar(27)//'[38;2;123;160;93m...completed'//achar(27)//'[0m'
   write(6,*) ' '
end if

if (al == 2_ISP) then
   write(6,*) ' '
   write(6,*) ''//achar(27)//'[38;2;123;160;93mVolume Area HSO calculation...'//achar(27)//'[0m'
   call vol_ar_hso
   write(6,*) ''//achar(27)//'[38;2;123;160;93m...completed'//achar(27)//'[0m'
   write(6,*) ' '
end if

! v3.5 - moduli di estensione: si attivano solo se esistono i file di configurazione
call dam_siting   ! sezioni di sbarramento e curve H-A-V        (dam_siting.dat)
call hand_map     ! HAND, depressioni, zone di accumulo         (hand.dat)


! write(6,*) ' '
! write(6,*) ''//achar(27)//'[38;2;123;160;93mASCII .dat format file writing...'//achar(27)//'[0m'
! call datout_int
! write(6,*) ''//achar(27)//'[38;2;123;160;93m...completed'//achar(27)//'[0m'
! write(6,*) ' '

! write(6,*) ' '
! write(6,*) ''//achar(27)//'[38;2;123;160;93mASCII .dat format file writing...'//achar(27)//'[0m'
! call datout
! write(6,*) ''//achar(27)//'[38;2;123;160;93m...completed'//achar(27)//'[0m'
! write(6,*) ' '

! shapefile saving
ffss=1_ISP ! writing thalweg point if selected in the header
call shapeout 
ffss=2_ISP ! writing thalweg network if selected in the header
call shapeout
! ffss=3_ISP ! 
! call shapeout 
ffss=4_ISP ! writing endorheic points if selected in the header
call shapeout 
ffss=5_ISP ! writing saddle points if selected in the header
call shapeout 
ffss=6_ISP ! writing saddle spill network if selected in the header
call shapeout
if (bas_flp == 0_ISP) then  
   ffss=9_ISP ! writing thalweg network single elements if selected in the header
   call shapeout 
end if


! WRITE(6,*) 'ATTENZIONE: Mutal distance calculation è dentro la riduzione di dimensione'
! WRITE(6,*) 'se questa non c''è non viene calcolata (Linea 670 ridge_point.f90)'
! WRITE(6,*) 'anche la definizione dei A_inflow max'

write(6,*) ' '
write(6,*) ''//achar(27)//'[38;2;123;160;93m...nested subroutines terminated'//achar(27)//'[0m'

write(6,*) ' '
write(6,*) 'n_rdpnt, size(rd_pt) = ', n_rdpnt, size(rd_pt)

if (n_rdpnt < size(rd_pt)) then 
   write(6,*) 'the number of rd_pt elements are less then allocated'   
   write(6,*) 'elements splitted = ', n_rdpnt-n_rdpnt_old
   write(6,*) 'elements added to rd_pt= ', n_rdpnt-n_rdpnt_old
   write(6,*) 'elements with more then 2 neighbor pnts', cnt_sdl_2pt
   allocate(tmp_rd(n_rdpnt))
   do cnt_rdpt=1,n_rdpnt
      tmp_rd(cnt_rdpt)%i=rd_pt(cnt_rdpt)%i
      tmp_rd(cnt_rdpt)%j=rd_pt(cnt_rdpt)%j
      tmp_rd(cnt_rdpt)%Z=rd_pt(cnt_rdpt)%Z
      tmp_rd(cnt_rdpt)%id_pnt=rd_pt(cnt_rdpt)%id_pnt
      ! md è una subroutine dentro mutual_distance.f90
       if (dr_pt(rd_pt(cnt_rdpt)%id_drpt1)%dpl > 0_ISP .and. dr_pt(rd_pt(cnt_rdpt)%id_drpt2)%dpl > 0_ISP) then
          call md(rd_pt(cnt_rdpt)%id_drpt1,rd_pt(cnt_rdpt)%id_drpt2,rd_pt(cnt_rdpt)%md)   
       end if
   end do
   do cnt_rdpt=1,n_rdpnt
      tmp_rd(cnt_rdpt)%md=rd_pt(cnt_rdpt)%md
      tmp_rd(cnt_rdpt)%id_drpt1 =>rd_pt(cnt_rdpt)%id_drpt1
      tmp_rd(cnt_rdpt)%id_drpt2 => rd_pt(cnt_rdpt)%id_drpt2
      tmp_rd(cnt_rdpt)%nen=rd_pt(cnt_rdpt)%nen
      allocate(tmp_rd(cnt_rdpt)%id_neigh(tmp_rd(cnt_rdpt)%nen))
      do cnt_el=1,tmp_rd(cnt_rdpt)%nen
         tmp_rd(cnt_rdpt)%id_neigh(cnt_el)%id_pnt => tmp_rd( rd_pt(cnt_rdpt)%id_neigh(cnt_el)%id_pnt )%id_pnt
      end do
      deallocate(rd_pt(cnt_rdpt)%id_neigh)  ! aggiunto il 25/07/2025 dopo verifica con valgrind
      if (associated(rd_pt(cnt_rdpt)%id_rdl)) deallocate(rd_pt(cnt_rdpt)%id_rdl)    ! aggiunto il 25/07/2025 dopo verifica con valgrind
      tmp_rd(cnt_rdpt)%id_sdl => rd_pt(cnt_rdpt)%id_sdl
      tmp_rd(cnt_rdpt)%junc=rd_pt(cnt_rdpt)%junc
   end do
   deallocate(rd_pt)
   allocate(rd_pt(n_rdpnt))
   do cnt_rdpt=1,n_rdpnt
      rd_pt(cnt_rdpt)%i=tmp_rd(cnt_rdpt)%i
      rd_pt(cnt_rdpt)%j=tmp_rd(cnt_rdpt)%j
      rd_pt(cnt_rdpt)%Z=tmp_rd(cnt_rdpt)%Z
      rd_pt(cnt_rdpt)%id_pnt=tmp_rd(cnt_rdpt)%id_pnt
   end do
   do cnt_rdpt=1,n_rdpnt
      rd_pt(cnt_rdpt)%md=tmp_rd(cnt_rdpt)%md
      rd_pt(cnt_rdpt)%id_drpt1 => tmp_rd(cnt_rdpt)%id_drpt1
      rd_pt(cnt_rdpt)%id_drpt2 => tmp_rd(cnt_rdpt)%id_drpt2
      rd_pt(cnt_rdpt)%A_in=maxval((/dr_pt(rd_pt(cnt_rdpt)%id_drpt1)%A_in, dr_pt(rd_pt(cnt_rdpt)%id_drpt2)%A_in/))
      rd_pt(cnt_rdpt)%A_in_min=minval((/dr_pt(rd_pt(cnt_rdpt)%id_drpt1)%A_in, dr_pt(rd_pt(cnt_rdpt)%id_drpt2)%A_in/))
      rd_pt(cnt_rdpt)%nen=tmp_rd(cnt_rdpt)%nen
      allocate(rd_pt(cnt_rdpt)%id_neigh(rd_pt(cnt_rdpt)%nen))
      do cnt_el=1,tmp_rd(cnt_rdpt)%nen
         rd_pt(cnt_rdpt)%id_neigh(cnt_el)%id_pnt => rd_pt( tmp_rd(cnt_rdpt)%id_neigh(cnt_el)%id_pnt )%id_pnt
      end do
      deallocate(tmp_rd(cnt_rdpt)%id_neigh)
      rd_pt(cnt_rdpt)%id_sdl => tmp_rd(cnt_rdpt)%id_sdl
      rd_pt(cnt_rdpt)%junc=tmp_rd(cnt_rdpt)%junc
   end do
   deallocate(tmp_rd)
   write(6,*) 'new rd_pt size', size(rd_pt)
   write(6,*) ' '
end if


call cpu_time(finish_time)
call date_and_time(values = dt_end)
elapsed_time=finish_time-start_time
hours=elapsed_time/sph
minutes=mod(elapsed_time, sph)/ms
seconds=mod(minutes*ms, ms)
write(6,'(a,i4,a1,i3,a1,f6.2,a)') ''//achar(27)//'[38;2;10;156;253m cpu time :', int(hours),'h',int(minutes), &
     'm',seconds,'s'//achar(27)//'[0m'

start_time=real(dt_start(7))+real(dt_start(8))/1000_RSP+real(dt_start(6))*ms+real(dt_start(5))*sph
finish_time=real(dt_end(7))+real(dt_end(8))/1000_RSP+real(dt_end(6))*ms+real(dt_end(5))*sph
elapsed_time=finish_time-start_time
hours=elapsed_time/sph
minutes=mod(elapsed_time, sph)/ms
seconds=mod(minutes*ms, ms)
write(6,'(a,i4,a1,i3,a1,f6.2,a)') ''//achar(27)//'[38;2;10;156;253m wall-clock time :', int(hours),'h',int(minutes), &
    'm',seconds,'s'//achar(27)//'[0m'


deallocate(dr_pt_in)
! ciclo do aggiunto il 23/07/2025 dopo verifica con valgrind
do cnt=1,n_outnet
   do cnt_el=1,out_net(cnt)%nel
      if (associated(out_net(cnt)%id_pnts(cnt_el)%id_pnt)) nullify(out_net(cnt)%id_pnts(cnt_el)%id_pnt)
   end do
   if (associated(out_net(cnt)%id_pnts)) deallocate(out_net(cnt)%id_pnts)
end do
deallocate(out_net)
! ciclo do aggiunto il 23/07/2025 dopo verifica con valgrind
do cnt=1,n_drnet
   do cnt_el=1,dr_net(cnt)%nel
      if (associated(dr_net(cnt)%id_pnts(cnt_el)%id_pnt)) nullify(dr_net(cnt)%id_pnts(cnt_el)%id_pnt)
   end do
   if (associated(dr_net(cnt)%id_pnts)) deallocate(dr_net(cnt)%id_pnts)
   do cnt_el=1,dr_net(cnt)%n_jun
      if (associated(dr_net(cnt)%id_in(cnt_el)%id_ch)) nullify(dr_net(cnt)%id_in(cnt_el)%id_ch)
   end do 
   if (associated(dr_net(cnt)%id_in)) deallocate(dr_net(cnt)%id_in)      
end do
deallocate(dr_net)
deallocate(dr_pt)
deallocate(sdl_pt)
deallocate(endo_pt)
deallocate(mat_id)
write(6,*) 'Useless arrays deallocated'


end subroutine ridge_point
