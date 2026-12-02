package js7.base.catsutils

import cats.kernel.Monoid
import cats.syntax.applicativeError.*
import cats.syntax.flatMap.*
import cats.syntax.foldable.*
import cats.syntax.functor.*
import cats.syntax.parallel.*
import cats.syntax.traverse.*
import cats.{Applicative, ApplicativeError, Functor, Monad, MonadError, Parallel, Traverse}
import js7.base.problem.Checked
import scala.util.{Failure, Success, Try}

object CatsExtensions:

  extension [F[_], A](underlying: F[A])

    def traverseCombine[G[_], B](f: A => G[B])
      (using Traverse[F], Applicative[G], Monoid[B])
    : G[B] =
      underlying.traverse(f).map(_.combineAll)

    def parTraverseCombine[P[_], B](f: A => P[B])
      (using Traverse[F], Parallel[P], Functor[P], Monoid[B])
    : P[B] =
      underlying.parTraverse(f).map(_.combineAll)

    /** Like attempt, but returns a Try. */
    def tryIt(using F: ApplicativeError[F, Throwable]): F[Try[A]] =
      underlying.map(Success(_)).handleError(Failure(_))

    /** Like rethrow, but from a Try. */
    def untry[A1](using F: MonadError[F, Throwable], ev: A =:= Try[A1]): F[A1] =
      underlying.asInstanceOf[F[Try[A1]]].flatMap:
        case Failure(t) => F.raiseError(t)
        case Success(a) => F.pure(a)


  extension [F[_], A](underlying: F[Option[A]])
    /** Like flatMap, but only if Some. */
    def flatMapSome[B](f: A => F[B])(using F: Monad[F]): F[Option[B]] =
      underlying.flatMap:
        case None => F.pure(None)
        case Some(a) => f(a).map(Some(_))

    /** Like flatTap, but only if Some. */
    def flatTapSome[B](f: A => F[B])(using F: Monad[F]): F[Option[A]] =
      underlying.flatTap:
        case None => F.unit
        case Some(a) => f(a).void


  extension [F[_]](underlying: F[Boolean])
    /** Iff `this` monad yields true, return `body`, else return F unit. */
    def ifTrue(body: => F[Unit])(using F: Monad[F]): F[Unit] =
      underlying.flatMap:
        if _ then
          body
        else
          F.unit

    /** Iff `this` monad yields true, return `body`, else return `Monoid[A] empty`. */
    def ifTrue[A](body: => F[A])(using F: Monad[F], A: Monoid[A]): F[A] =
      underlying.flatMap:
        if _ then
          body
        else
          F.pure(A.empty)

    /** Iff `this` monad yields false, return `body`, else return F unit. */
    def ifFalse(body: => F[Unit])(using F: Monad[F]): F[Unit] =
      underlying.flatMap: bool =>
        if !bool then
          body
        else
          F.unit

    /** Iff `this` monad yields false, return `body`, else return `Monoid[A] empty`. */
    def ifFalse[A](body: => F[A])(using F: Monad[F], A: Monoid[A]): F[A] =
      underlying.flatMap: bool =>
        if !bool then
          body
        else
          F.pure(A.empty)


  extension [F[_], A](fa: F[Checked[A]])
    /** Throw on Left, otherwise return Right. */
    def orThrow(using F: MonadError[F, Throwable]): F[A] =
      fa.flatMap:
        case Left(problem) => F.raiseError(problem.throwable)
        case Right(a) => F.pure(a)
