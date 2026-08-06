# Racket Pairing Heaps

A functional programming project written in Racket that explores the implementation and practical use of pairing heaps. The project is developed in multiple stages, starting from the basic heap operations and gradually extending them to solve more complex problems involving movie collections and streaming reviews.

The focus is on building reusable abstractions and solving each task using a functional programming style.

## Overview

The project begins with a generic implementation of pairing heaps, supporting the standard operations required to build and manipulate heap structures efficiently. Instead of keeping the implementation tied to a single ordering, the merge operation is generalized so that both min-heaps and max-heaps can be derived from the same code.

Later stages use this abstraction to process collections of movies and their ratings.

## Pairing Heap Abstraction

The heap implementation is designed around a generic merge function that receives the comparison rule as a parameter. This allows the same implementation to support different heap variants without duplicating code.

The project includes operations such as:

* heap construction;
* insertion;
* merging;
* deletion of the root element;
* heap traversal and rebuilding.

This abstraction becomes the foundation for the remaining stages.

## Movie Processing

After defining the heap structure, the project applies it to movie-related data. Movies are represented through custom structures containing information such as title, rating, genre, duration, and additional metadata.

Using pairing heaps, the project efficiently extracts the best movies according to different criteria, including rating and duration, without relying on built-in sorting functions.

## Review Statistics

The final stage focuses on processing streams of movie reviews. As new ratings arrive, the median rating for every movie is updated dynamically.

To achieve this efficiently, each movie maintains two heaps:

* a max-heap containing the lower half of the ratings;
* a min-heap containing the upper half.

After every new review, the heaps are rebalanced and the current median is updated. This makes it possible to process rating streams incrementally instead of recomputing statistics from scratch.

## Project Structure

* `etapa2.rkt` – generic pairing heap implementation and movie processing utilities;
* `etapa3.rkt` – extracting the best movies using pairing heaps;
* `etapa4.rkt` – dynamic median computation for movie ratings.

## Notes

The project emphasizes functional programming principles such as recursion, higher-order functions, immutable data structures, and abstraction. Rather than treating pairing heaps as an isolated data structure, the implementation demonstrates how they can be reused to solve different problems while keeping the code modular and expressive.
