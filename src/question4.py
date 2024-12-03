# CW2, QUESTION 4

# a. (5 marks)

def next_permutation(xs):
    n = len(xs)

    # find the pivot
    i = n - 2

    while i >= 0 and xs [i] >= xs[i+1]:
        i -=1

    # If no pivot is found return none
    if i == -1:
       return None

    # Find the rightmost element greater than the pivot.
    j = n - 1

    while xs[j] <= xs[i]:
        j -= 1
    # Swap the pivot with this element
    xs[i] , xs[j] = xs [j] , xs [i]

    # Swap the pivot with this element
    leftpivot = i + 1
    rightpivot = n - 1
    while leftpivot < rightpivot:
        xs[leftpivot], xs [rightpivot] = xs [rightpivot] , xs [leftpivot]
        leftpivot += 1
        rightpivot -= 1
    return xs
        
# b. (5 marks)

# Calculation of factorial
def factorial(n):
    result = 1
    for i in range(2, n + 1):
        result *= i
    return result

def nth_permutation(xs, n):
    xs = xs[:]  # Make a copy of the list to avoid modifying the original list
    result = []

   # Calculate the total number of permutations
    total_permutations = factorial(len(xs))
    if n >= total_permutations or n < 0:
        return None  # Return None if n is out of range

    

    # Generate the nth permutation
    while len(xs) > 0:
        fact = factorial(len(xs) - 1)  # Calculate the factorial of the remaining elements
        index = n // fact  # Determine which element to select by dividing n with the factorial
        result.append(xs[index])  # Add the element at 'index' to the result

        
        new_xs = []
        for i in range(len(xs)):
            if i != index:
                new_xs.append(xs[i])
        xs = new_xs  # Update xs to be the new list containing the remaining elements.

        # Update n for the next step by taking the remainder of n divvided by the factorial.
        n %= fact

    return result




if __name__ == '__main__':
    print(next_permutation([3,1,2,4]))    # [3,1,4,2]
    

    print(nth_permutation([0,1,2], 3))    # [1,2,0]
    print(nth_permutation([1,2,3,4], 12)) # [3,1,2,4]
