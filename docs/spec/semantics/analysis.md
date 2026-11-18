# Semantic Analysis Process

This is an informal description of the steps that semantic analysis performs, it is mostly for the author to work on semantic details.

- Start from the module expression

    - Add all referenced declarations/blocks to the analysis stack

- Loop until the analysis stack is empty
    
    - Pop the top of the stack and start analyzing the item
    - 
