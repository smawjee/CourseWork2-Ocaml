# CW2, QUESTION 3

class RoseTree:

# a. (5 marks)

    # Initialise the root tree with a tuple of root and children
    def __init__(self, tree):
        # The 'nodes' list stores tuples, each consisting of a node and its children 
    #  We start by adding a tuple of the root node and its children to 'nodes'
    
        self.root,self.children = tree

    # Retrieve an item from the tree by making use of a list of indices
    def __getitem__(self, xs):
        current = self.root,self.children
        for index in xs:
            # Check if index is out of bounds
            if index < 0 or index >= len(current[1]):
                raise IndexError("Index Out Of Bounds")
            # Move towards the next childNode
            current = current[1][index]
            # Return the root value of the final node.
        return current[0]





# b. (5 marks)
    # Initialize the iterator for the tree with the root and child node.
    def __iter__(self):
        # The 'nodes' list stores tuples, each consisting of a node and its children 
        # We start by adding a tuple of the root node and its children to 'nodes'
    
        self.nodes = [(self.root,self.children)]
        return self

    # Define the next element in the iteration
    def __next__(self):

        # Check if there are no more nodes to iterate through and if there are none raise StopIteration error
        if not self.nodes:
            raise StopIteration
        
        # Retrieve the current node and child node
        node,children = self.nodes[-1]

        # Remove the current node from the list of nodes.
        self.nodes = self.nodes[:-1]
    
         # Create a reverse list to add the childNodes to the node list in reverse order.
        reverse = []
        for xs in children:
            reverse = [xs] + reverse

        # Add the reversed children to the nodes list
        self.nodes += reverse

        # Return the value of the node
        return node
    

rt = ('a', [ ('b', [])
           , ('c', [ ('d', [])
                   , ('e', [])
                   , ('f', [])
                   , ('g', [])
                   ])
           , ('h', [ ('i', [])
                   ])
           ]
     )

if __name__ == '__main__':
    example = RoseTree(rt)

    print("Part a:")
    print(example[[]])
    print(example[[0]])
    print(example[[1]])
    print(example[[1,0]])
    print(example[[1,2]])

    # Further test cases
    print(example[[1, 3]])
    print(example[[2]])
    print(example[[2, 0]])

    print("\nPart b:")
    print([ x for x in example ])

    # Provide further testing output and examples below.
    # print(example[[1, 3]])
    # print(example[[2]])
    # print(example[[2, 0]])