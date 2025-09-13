module ttt
    implicit none

    private
    public print_board, state, try_move, update_state, swap_player

    ! reshape is using matrix index format...
    character :: board(3, 3) = reshape(['1', '4', '7', '2', '5', '8', '3', '6', '9'], [3, 3])

    character :: current_player = 'x'
    character :: state = 'c'

contains

    subroutine print_board()
        implicit none
        integer :: i

        print *, "current player: ", current_player
        do i = 1,3
            ! print *, board(i, :)
            write (*,*) board(i, 1), " ", board(i, 2), " ", board(i, 3)
        end do
    end subroutine print_board

    function try_move(position) result(success)
        implicit none
        integer, intent(in) :: position
        logical :: success
        integer :: i, j

        i = (position - 1) / 3 + 1
        j = mod(position - 1, 3) + 1

        if (position < 1 .or. position > 9) then
            success = .false.
            return
        end if

        if (board(i, j) < '1' .or. board(i, j) > '9') then
            success = .false.
            return
        endif

        board(i, j) = current_player

        success = .true.
        return
    end function try_move

    subroutine update_state()
        implicit none
        integer :: i, j

        do i = 1, 3
            if (all(board(i, :) == current_player)) then
                state = current_player
                return
            end if
            if (all(board(:, i) == current_player)) then
                state = current_player
                return
            end if
        end do

        if (all([board(1,1), board(2,2), board(3,3)] == current_player)) then
            state = current_player
            return
        end if
        if (all([board(3,1), board(2,2), board(1,3)] == current_player)) then
            state = current_player
            return
        end if

        do i = 1, 3
            do j = 1, 3
                if (board(i,j) /= 'x' .and. board(i,j) /= 'o') then
                    return
                end if
            end do
        end do

        state = 'd'
    end subroutine update_state

    subroutine swap_player()
        if (current_player == 'x') then
            current_player = 'o'
        else
            current_player = 'x'
        endif
    end subroutine swap_player

end module ttt

program ttt_prog
    use ttt
    implicit none

    integer :: i
    logical :: move_valid

    do while (state == 'c')
        call print_board()
        
        print *, "Move: "
        read (*,*) i
        
        move_valid = try_move(i)
        if (.not. move_valid) then
            print *, "Invalid move"
            cycle
        end if

        call update_state()
        if (state == 'c') then
            call swap_player()
        end if
    end do

    if (state == 'x') then
        print *, "X won!"
    elseif (state == 'o') then 
        print *, "O won!"
    else
        print *, "Draw!"
    endif

end program ttt_prog
