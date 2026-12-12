subroutine line_count(io, n)
    implicit none
    integer, intent(in) :: io
    integer, intent(out) :: n
    integer :: ios

    n = 0
    do
        read(io, *, iostat=ios)
        if (is_iostat_end(ios)) then
            exit
        else if (ios /= 0) then
            error stop "Read error."
        end if
        n = n + 1
    end do
    rewind(io)
end subroutine

subroutine unique_numbers(io, n)
    implicit none
    integer, intent(in) :: io
    integer, intent(out) :: n
    integer :: lines, ios, current
    integer, allocatable :: uniques(:)

    call line_count(io, lines)
    allocate(uniques(lines/2)) ! surely there's less uniques than half the lines

    n = 0
    do
        read(io, *, iostat=ios) current
        if (is_iostat_end(ios)) exit

        if (.not. ANY(uniques==current)) then
            n = n + 1
            uniques(n) = current
        end if

    end do

    deallocate(uniques)
    rewind(io)
end subroutine

program day1
    implicit none
    integer :: input, ios, uniques, i, j, current, contender, contender_count, champ, champ_count, champ_idx
    integer, allocatable :: numbers(:,:)
    integer, dimension(3) :: highest, lowest

    open(unit=input, iostat=ios, file="real.txt", status="old", action="read")
    if (ios /= 0) then
        error stop "Fatal error: Could not open file."
    end if

    call unique_numbers(input, uniques)
    allocate(numbers(2,uniques))
    numbers(:,:) = -1
    i=1
    do
        read(input, *, iostat = ios) current

        if (is_iostat_end(ios)) exit

        do i = 1, uniques
            if (numbers(1,i)==current) then
                numbers(2,i) = numbers(2,i) + 1
                exit
            else if (numbers(1,i)==-1) then
                numbers(1,i) = current
                numbers(2,i) = 1
                exit
            end if
        end do
    end do

    highest(:) = 0
    lowest(:) = 0
    !do j = 1, 3
    !    champ = 0
    !    champ_count = 0
    !    champ_idx = -1
    !    do i = 1, uniques
    !        contender = numbers(1,i)
    !        contender_count = numbers(2,i)
    !        if (contender==-1) then
    !            cycle
    !        else if (contender_count>champ_count) then
    !            champ = contender
    !            champ_count = contender_count
    !            champ_idx = i
    !        end if
    !    end do
    !    numbers(1,champ_idx) = -1
    !    highest(j) = champ
    !end do
    do j = 1, 3
        champ = 500
        champ_count = 500
        champ_idx = -1
        do i = 1, uniques
            contender = numbers(1,i)
            contender_count = numbers(2,i)
            if (contender==-1) then
                cycle
            else if (contender_count<champ_count) then
                champ = contender
                champ_count = contender_count
                champ_idx = i
            end if
        end do
        numbers(1,champ_idx) = -1
        lowest(j) = champ
    end do

    print *, highest
    print *, highest(1)*highest(2)*highest(3)
    print *, lowest
    print *, lowest(1)*lowest(2)*lowest(3)

    deallocate(numbers)
    close(input)
end program day1