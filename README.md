# Flocking-Behavior-Simulator

A Scala-based multi-agent simulation inspired by Craig Reynolds' Boids model. The project explores emergent behavior through interactions between different agent types, including Hunters, Hordes, and Gatherers.

## Overview

Boids simulates autonomous agents moving in a shared environment according to simple behavioral rules. Despite each agent following only local rules, complex collective behavior emerges naturally.

The simulation extends the traditional Boids model by introducing multiple agent species with distinct characteristics and objectives.

## Agent Types

### Hunters
- Predatory agents
- Pursue other boids
- Larger size and distinct appearance

### Hordes
- Standard flocking agents
- Follow cohesion, alignment, and separation rules
- Move collectively as groups

### Gatherers
- Resource-oriented agents
- Prioritize exploration and collection behaviors
- Maintain avoidance and navigation rules

## Features

- Multi-agent ecosystem
- Real-time flocking simulation
- Emergent collective behavior
- Species-specific behaviors
- Custom visual representation
- Vector-based movement system
- Configurable simulation parameters

## Core Concepts

### Flocking Rules

The simulation is based on three fundamental boid behaviors:

1. **Separation**
   - Avoid crowding nearby agents

2. **Alignment**
   - Match the velocity of neighboring agents

3. **Cohesion**
   - Move toward the center of nearby agents

### Extended Behaviors

- Hunting
- Gathering
- Species interaction
- Dynamic movement strategies

## Technologies

- Scala 3
- Functional Programming
- Agent-Based Modeling
- Vector Mathematics
- Simulation Systems

## Project Structure

```text
src/
├── boids/
│   ├── Boid.scala
│   ├── Hunters.scala
│   ├── Hordes.scala
│   └── Gatherers.scala
│
├── simulation/
├── rendering/
└── utilities/
```

## Learning Objectives

- Agent-based simulation
- Emergent systems
- Functional programming in Scala
- Object-oriented design
- Vector-based movement algorithms
- Swarm intelligence concepts
