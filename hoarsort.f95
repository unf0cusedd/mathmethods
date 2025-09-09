program quicksort_demo
    implicit none
    integer, parameter :: n = 10
    integer :: arr(n) = [9, 7, 5, 11, 12, 2, 14, 3, 10, 6]

    ! Вывод массива до сортировки
    print *, 'Array before sorting:'
    call print_array(arr)

    ! Сортировка массива
    call quicksort(arr, 1, n)

    ! Вывод массива после сортировки
    print *, 'Array after sorting:'
    call print_array(arr)

contains

    ! Процедура быстрой сортировки
    recursive subroutine quicksort(a, low, high)
        integer, intent(inout) :: a(:)
        integer, intent(in) :: low, high !low и high - номер левой и правой границы массива
        integer :: pivot_index !индекс опорного элемента

        if (low < high) then !если так то в массиве больше 1 элемента то есть нужна сортировка
            ! Получаем индекс элемента, который находится на правильной позиции
            pivot_index = partition(a, low, high)

            ! Рекурсивно сортируем левую и правую части
            call quicksort(a, low, pivot_index - 1)
            call quicksort(a, pivot_index + 1, high)
        end if
    end subroutine quicksort

    ! Процедура разделения массива (часть алгоритма быстрой сортировки)
    function partition(a, low, high) result(pivot_index) !после каждой итерации возвращает значение позиции опорного элемента
        integer, intent(inout) :: a(:) !массив на вход
        integer, intent(in) :: low, high
        integer :: pivot_index
        integer :: pivot, i, j, temp !сделать для FLOAT

        pivot = a(high)  ! Выбираем опорный элемент
        i = low - 1

        do j = low, high - 1
            if (a(j) <= pivot) then
                i = i + 1
                ! Меняем местами a(i) и a(j)
                temp = a(i)
                a(i) = a(j)
                a(j) = temp
            end if
        end do

        ! Меняем местами опорный элемент и a(i+1)
        temp = a(i + 1)
        a(i + 1) = a(high)
        a(high) = temp

        pivot_index = i + 1
    end function partition

    ! Процедура вывода массива
    subroutine print_array(a)
        integer, intent(in) :: a(:)
        integer :: i

        do i = 1, size(a)
            write(*, '(I0,1X)', advance='no') a(i)
        end do
        print *
    end subroutine print_array

end program quicksort_demo