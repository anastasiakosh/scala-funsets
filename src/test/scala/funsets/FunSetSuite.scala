package funsets

/**
 * This class is a test suite for the methods in object FunSets.
 *
 * To run this test suite, start "sbt" then run the "test" command.
 */
class FunSetSuite extends munit.FunSuite:

  import FunSets.*

  test("contains is implemented") {
    assert(contains(x => true, 100))
  }

  /**
   * When writing tests, one would often like to re-use certain values for multiple
   * tests. For instance, we would like to create an Int-set and have multiple test
   * about it.
   *
   * Instead of copy-pasting the code for creating the set into every test, we can
   * store it in the test class using a val:
   *
   *   val s1 = singletonSet(1)
   *
   * However, what happens if the method "singletonSet" has a bug and crashes? Then
   * the test methods are not even executed, because creating an instance of the
   * test class fails!
   *
   * Therefore, we put the shared values into a separate trait (traits are like
   * abstract classes), and create an instance inside each test method.
   *
   */

  trait TestSets:
    val s1 = singletonSet(1)
    val s2 = singletonSet(2)
    val s3 = singletonSet(3)
    val sNeg = singletonSet(-5)
    val sZero = singletonSet(0)
    val s123 = union(union(s1, s2), s3)

  /**
   * This test is currently disabled (by using .ignore) because the method
   * "singletonSet" is not yet implemented and the test would fail.
   *
   * Once you finish your implementation of "singletonSet", remove the
   * .ignore annotation.
   */

    test("singleton set one contains one".ignore) {
    
    /**
     * We create a new instance of the "TestSets" trait, this gives us access
     * to the values "s1" to "s3".
     */
    new TestSets:
      /**
       * The string argument of "assert" is a message that is printed in case
       * the test fails. This helps identifying which assertion failed.
       */
      assert(contains(s1, 1), "Singleton")
  }

  test("union contains all elements of each set") {
    new TestSets:
      val s = union(s1, s2)
      assert(contains(s, 1), "Union 1")
      assert(contains(s, 2), "Union 2")
      assert(!contains(s, 3), "Union 3")
  }

  test("intersect contains only comon elements") {
    new TestSets:
      val s12 = union(s1, s2)
      val s23 = union(s2, s3)
      val inter = intersect(s12, s23)
      assert(contains(inter, 2), "Intersect 2")
      assert(!contains(inter, 1), "Intersect 1")
      assert(!contains(inter, 3), "Intersect 3")
  }

  test("diff contains elements of s not in t") {
    new TestSets:
      val s12 = union(s1, s2)
      val sDiff = diff(s12, s1)
      assert(contains(sDiff, 2), "Diff should contain 2")
      assert(!contains(sDiff, 1), "Diff should not contain 1")
  }

  test("filter selects elements that satisfy predicate") {
    new TestSets:
      val evenSet = filter(union(s1, s2), x => x % 2 == 0)
      assert(contains(evenSet, 2), "Filter even should contain 2")
      assert(!contains(evenSet, 1), "Filter even should not contain 1")
  }

  test("forall works foe all elements in set") {
    new TestSets:
      val allPositive = forall(union(s1, s2), _ > 0)
      assert(allPositive, "All elements are positive")
      val notAllPositive = forall(union(s1, sNeg), _ > 0)
      assert(!notAllPositive, "Not all elements are positive")
  }

  test("exists checks if at least one elements satisfies predicate") {
    new TestSets:
      val hasEven = exists(union(s1, s2), _ % 2 == 0)
      assert(hasEven, "There is an even number")
      val hasNegative = exists(union(s1, sNeg), _ < 0)
      assert(hasNegative, "There is no negative number")
  }

  test("map transforms elements correctly") {
    new TestSets:
      val mapped = map(s123, _ * 2)
      assert(contains(mapped, 2), "Map should contain 2")
      assert(contains(mapped, 4), "Map should contain 4")
      assert(contains(mapped, 6), "Map should contain 6")
      assert(!contains(mapped, 3), "Map should contain 3")
  }

  test("empty set behavior") {
      val empty: FunSet = x => false
      assert(!contains(empty, 0), "Empty should not contain anything")
      assert(!exists(empty, _=> true), "Exists on empty should be false")
      assert(forall(empty, _ => false), "Forall on empty should be true (vacuously)")
  }

  test("complex filter + map composition") {
  new TestSets:
    val s = union(union(s1, s2), s3)
    val filtered = filter(s, _ >= 2)
    val mapped = map(filtered, _ * 10)
    assert(!contains(mapped, 10), "Should not contain 10")
    assert(contains(mapped, 20), "Should not contain 20")
    assert(contains(mapped, 30), "Should not contain 30")
  }

  test("negatives and zero handled correctly") {
    new TestSets:
      val s = union(sNeg, sZero)
      assert(contains(s, -5), "Contains negative number")
      assert(contains(s, 0), "Contains 0")
      val positiveOnly = filter(s, _ > 0)
      assert(!exists(positiveOnly, _ => true), "No positive numbers")
  }

  test("for upper bound test") {
    new TestSets:
      val s = singletonSet(1001)
      assert(forall(s, _ < 1000), "Element beyond bound should be ignored (so true)")
  }

  test("boundary values -1000 and 1000 are considered by forall/exists") {
    val boundarySet: FunSet = x => x == -1000 || x == 1000
    assert(forall(boundarySet, x => x.abs == 1000), "Both boundary elements satisfy abs == 1000")
    assert(exists(boundarySet, _ == -1000), "Exists should find -1000")
    assert(exists(boundarySet, _ == 1000), "Exists should find 1000")
    assert(!forall(boundarySet, _ > 0), "Not all boundary elements are > 0")
  }

  test("map with collisions (non-injective f) retains expected elements") {
    new TestSets:
      val s = union(union(s1, s2), s3)
      val mapped = map(s, x => x % 2)
      assert(contains(mapped, 0), "Mapped should contain 0 (from 2)")
      assert(contains(mapped, 1), "Mapped should contain 1 (from 1 and 3)")
      assert(!contains(mapped, 2), "Mapped should not contain 2")
  }

  test("filter that removes all elements yields empty behaviour for forall/exists") {
    val sAll: FunSet = x => x >= -5 && x <= 5
    val none = filter(sAll, _ => false)
    assert(!exists(none, _ => true), "Exists on filtered-empty should be false")
    assert(forall(none, _ => false), "Forall on filtered-empty should be true (vacuous)")
  }

  test("intersect/union with large ranges and empty") {
    val bigRange: FunSet = x => x >= -500 && x <= 500
    val empty: FunSet = _ => false
    val u = union(bigRange, empty)
    val i = intersect(bigRange, empty)
    assert(contains(u, 0), "Union with empty should keep bigRange elements")
    assert(!contains(i, 0), "Intersect with empty should be empty")
  }

  test("map preserves boundary values correctly") {
    val s = singletonSet(999)
    val mapped = map(s, x => x + 1)
    assert(exists(mapped, _ == 1000), "Mapping should include f(999) = 1000")
    assert(!contains(mapped, 1001), "1001 is outside bound, should not appear")
  }


  test("composition: map + filter + union correctness") {
    val negatives: FunSet = x => x < 0 && x >= -10
    val pos = singletonSet(5)
    val mapped = map(negatives, x => -x)
    val combined = union(mapped, pos)
    assert(contains(combined, 1), "mapped should contain 1 (from -1)")
    assert(contains(combined, 5), "combined should contain 5 (from mapped or pos)")
    val gt5 = filter(combined, _ > 5)
    assert(!contains(gt5, 1))
    assert(forall(gt5, _ > 5) || !exists(gt5, _ => true), "gt5 should satisfy predicate or be empty")
  }

  test("forall with predicate that references bound extremes") {
    val fullBound: FunSet = x => x >= -1000 && x <= 1000
    assert(forall(fullBound, x => x >= -1000 && x <= 1000), "All elements in bound satisfy bound predicate")
    assert(!forall(fullBound, x => x > -1000), "Not all elements are > -1000 (since -1000 exists)")
  }

  test("exists correctly returns false when predicate true only outside bound") {
    val sOutside: FunSet = x => x == 2000
    assert(!exists(sOutside, _ == 2000), "Exists should treat out-of-bound elements as not present")
    assert(forall(sOutside, _ => true), "Forall over out-of-bound single should be vacuously true")
  }

  import scala.concurrent.duration.*
  override val munitTimeout = 10.seconds
