package boids

import munit.Assertions.*
import cs214.*
import upickle.default.*

val DELTA = 0.01f

// --- Equality helpers ---

def equalsFloat(f1: Float, f2: Float): Boolean =
  val exactlyTheSame = java.lang.Float.compare(f1, f2) == 0
  val almostTheSame = Math.abs(f1 - f2) <= DELTA
  exactlyTheSame || almostTheSame

def equalsBoid(b1: Boid, b2: Boid): Boolean =
  equalsFloat(b1.position.x, b2.position.x) &&
  equalsFloat(b1.position.y, b2.position.y) &&
  equalsFloat(b1.velocity.x, b2.velocity.x) &&
  equalsFloat(b1.velocity.y, b2.velocity.y)

// --- Assertions ---

def assertEqualsVector2(obtained: Vector2, expected: Vector2)(using munit.Location) =
  assert(
    equalsFloat(obtained.x, expected.x) && equalsFloat(obtained.y, expected.y),
    s"Expected $expected but got $obtained"
  )

def assertEqualsBoid(obtained: Boid, expected: Boid)(using munit.Location) =
  assert(
    equalsBoid(obtained, expected),
    s"Expected boid $expected but got $obtained"
  )

def boidSequenceToSeqBoid(bs: BoidSequence): Seq[Boid] =
  Seq.unfold(bs)(s => Option.unless(s.isEmpty)((s.head, s.tail)))

def seqBoidToBoidSequence(sb: Seq[Boid]): BoidSequence =
  sb.foldRight[BoidSequence](BoidNil())((b, bs) => BoidCons(b, bs))

def assertEqualsBoidSequence(obtained: BoidSequence, expected: BoidSequence, physics: Physics)(using munit.Location) =
  val obt = boidSequenceToSeqBoid(obtained)
  val exp = boidSequenceToSeqBoid(expected)
  assert(
    obt.length == exp.length && obt.forall(o => exp.exists(e => equalsBoid(o, e))),
    s"Obtained sequence $obt does not match expected $exp"
  )

// --- JSON Parsing Helpers ---

def readTestCase(name: String)(using munit.Location) =
  val relPath = os.rel / "src" / "test" / "json" / (name + ".json")
  val testCaseRaw = os.read(os.pwd / relPath)
  ujson.read(testCaseRaw)

def jsonToBoidSequence(boids: ujson.Value): BoidSequence =
  seqBoidToBoidSequence(
    boids.arr.map { b =>
      val boidType =
        if b.obj.contains("boidType") then
          BoidType.valueOf(b("boidType").str)
        else BoidType.Gatherer // default fallback type
      Boid(
        Vector2(b("x").num, b("y").num),
        Vector2(b("vx").num, b("vy").num),
        boidType
      )
    }.toSeq
  )

def jsonToPhysics(physics: ujson.Value): Physics =
  upickle.default.read[Physics](physics)

def jsonToResources(resources: ujson.Value): Seq[Resource] =
  resources.arr.map(r => Resource(Vector2(r("x").num, r("y").num))).toSeq

// --- Test Runner ---

def runTestCase(name: String)(using munit.Location) =
  val testCase = readTestCase(name)
  val initBoids = jsonToBoidSequence(testCase("initialBoids"))
  val physics = jsonToPhysics(testCase("physics"))
  val resources =
    if testCase.obj.contains("resources") then jsonToResources(testCase("resources"))
    else Seq.empty[Resource]

  testCase("reference")
    .arr
    .map(jsonToBoidSequence)
    .toSeq
    .drop(1)
    .foldLeft(initBoids) { (world, expected) =>
      val next = tickWorld(world, physics, resources)
      assertEqualsBoidSequence(next, expected, physics)
      next
    }

// --- Required Readers for upickle ---

given boundingBoxRW: ReadWriter[BoundingBox] = macroRW
given physicsRW: ReadWriter[Physics] = macroRW
