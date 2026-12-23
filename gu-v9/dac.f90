! --------------------------------------------
!
! GU - Geomorphic Units
! 
! Subroutine dac: allow us to create the 
! distance-area curves for each sub-drainage 
! basin 
!
!---------------------------------------------

subroutine dac

use iso_fortran_env
use kinds
use tools

implicit none 

integer(i32)                            :: cnt_node, cnt_d, cnt_link, cnt_s2l, cnt_pnt
integer(i32)                            :: i_start, id_pt_curr, id_pt_prev, dim, s2l
integer(i32)                            :: A_in_1, A_in_s2l, A_link ! in queste variabili è contenuto il numero di celle, l'area è il prodotto tra loro e la risoluzione al 2
integer(i32)				      	    :: i, j
real(r32)                               :: dist_node, dist_pt, max_dpl
real(r32), dimension(:),allocatable     :: dpl_tmp ! downslope path length tra la cella corrente e la cella di chiusura del sottobacino corrente

write(6, *), '- Node d-A curve started...'

cnt_perc=10
step=10
do cnt_node= 1, n_node
    ! id_pt_curr=node(cnt_node)%id_node
    id_pt_curr=node(cnt_node)%id_twpt
    if (tw_pt(id_pt_curr)%n_ptin > 0) then
        dist_node=tw_pt(id_pt_curr)%dpl
        cnt_fifo=0
        pos_fifo=1        
        tw_pt(id_pt_curr)%id_gu=id_pt_curr
        ! sostituisce la linea sopra, 29/10/2025
        ! tw_pt(id_pt_curr)%id_gu=node(tw_pt(id_pt_curr)%pos_node)%id_node
        ! con l'if sottostante elimino i nodi che hanno solamente link in ingresso senza drenaggio effimero
        if (tw_pt(id_pt_curr)%n_ptin > node(cnt_node)%n_lkin) then
            allocate(fifo(tw_pt(id_pt_curr)%A_in))
            do cnt_el=1,tw_pt(id_pt_curr)%n_ptin
                cnt_s2l=0
                ! qui distinguo tra nodi che hanno solo drenaggio effimero/bacini di monte e nodi che hanno sia drenaggio effimero che costante.
                if (node(cnt_node)%n_lkin > 0) then ! se è verificata, ho sia drenaggio effimero che costante, altrimenti vado in else (drenaggio costante)
                    do cnt_link=1, node(cnt_node)%n_lkin
                        s2l=link( node(cnt_node)%id_lkin(cnt_link) )%id_pt( link( node(cnt_node)%id_lkin(cnt_link) )%n_pt-1)
                        if (tw_pt(id_pt_curr)%id_ptin(cnt_el) == s2l) then
                            cnt_s2l = cnt_s2l+1
                        end if
                    end do
                    if (cnt_s2l == 0) then
                        ! inizializza i bacini con contributi effimeri delle junction
                        cnt_fifo=cnt_fifo+1
                        fifo(cnt_fifo)=tw_pt(id_pt_curr)%id_ptin(cnt_el)
                    end if
                else 
                    ! inizializza il bacino di monte
                    cnt_fifo=cnt_fifo+1
                    fifo(cnt_fifo)=tw_pt(id_pt_curr)%id_ptin(cnt_el)  
                end if 
            end do
            ! per allocare dpl_tmp della dimensione minima necessaria possiamo calcolare l'area contribuente effettiva come la sottrazione
            ! tra A_in e l'area totale di ciascun link in ingresso
            allocate(dpl_tmp(tw_pt(id_pt_curr)%A_in))
            do while (cnt_fifo >= pos_fifo)   
                ! qui memorizzo dentro dpl_tmp la distanza di ciascuna cella del sottobacino corrente dalla cella di chiusura dello stesso                
                tw_pt(fifo(pos_fifo))%id_gu=id_pt_curr
                ! sostituisce la linea sopra, 29/10/2025
                !tw_pt(fifo(pos_fifo))%id_gu=node(tw_pt(id_pt_curr)%pos_node)%id_node
                dpl_tmp(pos_fifo)=tw_pt(fifo(pos_fifo))%dpl-dist_node  
                do cnt_el=1,tw_pt(fifo(pos_fifo))%n_ptin
                    cnt_fifo=cnt_fifo+1
                    fifo(cnt_fifo)=tw_pt(fifo(pos_fifo))%id_ptin(cnt_el) 
                end do
                pos_fifo=pos_fifo+1
            end do
            deallocate(fifo)
            max_dpl=maxval(dpl_tmp(1:pos_fifo-1))
            dim=int(ceiling(max_dpl/dx))
            allocate(node(cnt_node)%A(dim))
            allocate(node(cnt_node)%d(dim))
            node(cnt_node)%A=0
            ! la linea sotto si potrebbe sostituire con un ciclo do che permette di definire il vettore delle distanze con valori reali
            node(cnt_node)%d=(/(cnt_d, cnt_d=int(dx), dim*int(dx), int(dx))/)
            do cnt_el=1,pos_fifo-1
                i_start=int(ceiling(dpl_tmp(cnt_el)/dx))
                i_start=ceiling((dpl_tmp(cnt_el)/dx)-spacing(dpl_tmp(cnt_el)/dx))
                node(cnt_node)%A(i_start:)=node(cnt_node)%A(i_start:)+1
            end do
            node(cnt_node)%A(:)=node(cnt_node)%A(:)+1
            deallocate(dpl_tmp)
            node(cnt_node)%dim_dac=dim
        else   ! if  (tw_pt(id_pt_curr)%n_ptin > node(cnt_node)%n_lkin)
            allocate(node(cnt_node)%A(1))
            allocate(node(cnt_node)%d(1))
            node(cnt_node)%A=1
            node(cnt_node)%d=int(dx)
            node(cnt_node)%dim_dac=1
        end if ! if  (tw_pt(id_pt_curr)%n_ptin > node(cnt_node)%n_lkin)
    end if
    
    perc=real(cnt_node)/real(n_node)
    if (floor(perc*100) >= cnt_perc) then   
        write(6,'(a,i6,a)') ''//achar(27)//'[38;2;253;252;187m ',int(cnt_perc),'% completed'//achar(27)//'[0m'
        cnt_perc=cnt_perc+step       
    end if

end do

write(6, *), '- Node d-A curve completed.'
write(6, *), ''
write(6, *), '- Link d-A curve started.'

cnt_perc=10
step=10
do cnt_link=1, n_link
! ! Aggiunto 14 Luglio 2025
!     if (rs_x > 0.0 .and. rs_y > 0.0) then
! ! WRITE(6, *), 'ENTRATOOOOOOOOOOOO'
!         i=nint(yllcorner-rs_y+N*dy+dy/2)/dy
!         j=nint((rs_x-xllcorner+dx/2)/dx)
!         if ( tw_pt(link(cnt_link)%id_pt(link(cnt_link)%n_pt-1))%i == i .and. tw_pt(link(cnt_link)%id_pt(link(cnt_link)%n_pt-1))%j == j) then
!             out_link = link(cnt_link)%id_link
!         end if
!     end if
! WRITE(6, *), 'out_link', out_link

    if (link(cnt_link)%n_pt > 2) then
        A_in_1=tw_pt( link(cnt_link)%id_pt(1) )%A_in ! Area inflow del primo punto del link
        A_in_s2l=tw_pt( link(cnt_link)%id_pt(link(cnt_link)%n_pt-1) )%A_in ! Area inflow del penultimo punto del link
        A_link=A_in_s2l-A_in_1-(link(cnt_link)%n_pt-2)
        allocate(fifo(A_link))
        allocate(dpl_tmp(A_link))
        cnt_fifo=0
        pos_fifo=1
        do cnt_pnt=2, link(cnt_link)%n_pt-1
            id_pt_curr=link(cnt_link)%id_pt(cnt_pnt) 
            id_pt_prev=link(cnt_link)%id_pt(cnt_pnt-1) 
            tw_pt(id_pt_curr)%id_gu=link(cnt_link)%id_link*(-1)
            dist_pt=tw_pt(id_pt_curr)%dpl
            if (tw_pt(id_pt_curr)%n_ptin > 1) then
                ! inizializzazione del nuovo punto del link
                do cnt_el=1,tw_pt(id_pt_curr)%n_ptin
                    if (tw_pt(id_pt_curr)%id_ptin(cnt_el) /= id_pt_prev) then
                        cnt_fifo=cnt_fifo+1
                        fifo(cnt_fifo)=tw_pt(id_pt_curr)%id_ptin(cnt_el)
                    end if
                end do
                do while (cnt_fifo >= pos_fifo)   
                    tw_pt(fifo(pos_fifo))%id_gu=link(cnt_link)%id_link*(-1)
                    dpl_tmp(pos_fifo)=tw_pt(fifo(pos_fifo))%dpl-dist_pt  
                    do cnt_el=1,tw_pt(fifo(pos_fifo))%n_ptin
                        cnt_fifo=cnt_fifo+1
                        fifo(cnt_fifo)=tw_pt(fifo(pos_fifo))%id_ptin(cnt_el) 
                    end do
                    pos_fifo=pos_fifo+1
                end do
            end if ! if (tw_pt(id_pt_curr)%n_ptin > 1)
        end do ! do cnt_pnt=2, link(cnt_link)%n_pt-1
        max_dpl=max(maxval(dpl_tmp), dx)
        dim=int(ceiling(max_dpl/dx))
        allocate(link(cnt_link)%A(dim))
        allocate(link(cnt_link)%d(dim))
        link(cnt_link)%A=0
        ! la linea sotto si potrebbe sostituire con un ciclo do che permette di definire il vettore delle distanze con valori reali
        link(cnt_link)%d=(/(cnt_d, cnt_d=int(dx), dim*int(dx), int(dx))/)
        ! do cnt_el=1,size(dpl_tmp)
        do cnt_el=1,pos_fifo-1
            i_start=int(ceiling(dpl_tmp(cnt_el)/dx))
            i_start=ceiling((dpl_tmp(cnt_el)/dx)-spacing(dpl_tmp(cnt_el)/dx))
            link(cnt_link)%A(i_start:)=link(cnt_link)%A(i_start:)+1
        end do
        link(cnt_link)%A(:)=link(cnt_link)%A(:)+link(cnt_link)%n_pt-2
        link(cnt_link)%dim_dac=dim
        deallocate(fifo)
        deallocate(dpl_tmp)
    else
        dim=1
        allocate(link(cnt_link)%A(dim))
        allocate(link(cnt_link)%d(dim))
        link(cnt_link)%A=0
        link(cnt_link)%d=0
        link(cnt_link)%dim_dac=dim
    end if

    perc=real(cnt_link)/real(n_link)
    if (floor(perc*100) >= cnt_perc) then   
        write(6,'(a,i6,a)') ''//achar(27)//'[38;2;253;252;187m ',int(cnt_perc),'% completed'//achar(27)//'[0m'
        cnt_perc=cnt_perc+step       
    end if

end do

write(6, *), '- Link d-A curve completed.'


end subroutine dac
