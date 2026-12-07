package net.chwthewke.aoc

import cats.Id
import cats.Monad
import cats.Show
import cats.data.Kleisli
import cats.effect.IO
import scala.concurrent.duration.*

trait Shell:
  type In
  type Out
  type Effect[_]
  type Error

  given monadInstance: Monad[Effect] = scala.compiletime.deferred

  def read: Shell.Read[In]
  def eff: Shell.Eff[Effect, Error]
  def timeout: Duration
  def hasBonusInput( useSample: Boolean ): Boolean
  def show: Show[Out]

  def returns[O: Show]: Shell.Aux[Effect, In, O, Error]
  def reads[I]( read: Shell.Read[I] ): Shell.Aux[Effect, I, Out, Error]
  def withTimeout( timeout: Duration ): Shell.Aux[Effect, In, Out, Error]
  final def withBonusInput: Shell.Aux[Effect, In, Out, Error] = withBonusInput( forSample = true, forReal = true )
  def withBonusInput( forSample: Boolean = false, forReal: Boolean = false ): Shell.Aux[Effect, In, Out, Error]
  def sampleAware: Shell.Aux[Kleisli[Effect, Shell.IsSample, *], In, Out, Error]

object Shell:
  class Impl[F[_], I, O, E](
      override val read: Read[I],
      override val eff: Eff[F, E],
      override val timeout: Duration,
      val hasBonusInputForSample: Boolean,
      val hasBonusInputForReal: Boolean
  )( using
      val show: Show[O],
      M: Monad[F]
  ) extends Shell:
    type In     = I
    type Out    = O
    type Effect = F
    type Error  = E

    override lazy val monadInstance: Monad[F] = M

    override def hasBonusInput( useSample: Boolean ): Boolean =
      if ( useSample ) hasBonusInputForSample else hasBonusInputForReal

    private def copy0[F1[_], I1, O1, E1](
        read0: Read[I1] = read,
        eff0: Eff[F1, E1] = eff,
        timeout0: Duration = timeout,
        hasBonusInputForSample0: Boolean = hasBonusInputForSample,
        hasBonusInputForReal0: Boolean = hasBonusInputForReal
    )( using Show[O1], Monad[F1] ): Impl[F1, I1, O1, E1] =
      new Impl( read0, eff0, timeout0, hasBonusInputForSample0, hasBonusInputForReal0 )

    override def returns[O1: Show]: Aux[F, I, O1, E] = copy0()

    override def reads[I1]( read1: Read[I1] ): Aux[F, I1, O, E] = copy0( read0 = read1 )

    override def withTimeout( timeout1: Duration ): Aux[F, I, O, E] = copy0( timeout0 = timeout1 )

    override def withBonusInput( forSample: Boolean = false, forReal: Boolean = false ): Aux[F, I, O, E] =
      copy0( hasBonusInputForSample0 = forSample, hasBonusInputForReal0 = forReal )

    override def sampleAware: Aux[Kleisli[F, IsSample, *], I, O, E] =
      copy0( eff0 = Eff.SampleAware( eff ) )

  type Aux[F[_], I, O, E] = Shell { type In = I; type Out = O; type Effect = F; type Error = E }

  private val defaultTimeout: Duration = 1.minute

  private def withEffect[F[_]: Monad, E]( eff: Eff[F, E] ): Shell.Aux[F, Vector[String], Int, E] =
    new Impl( Read.Lines, eff, defaultTimeout, hasBonusInputForSample = false, hasBonusInputForReal = false )

  val default: Shell.Aux[Id, Vector[String], Int, Nothing] = withEffect( Eff.IdEff )

  val either: Shell.Aux[Either[String, *], Vector[String], Int, String] = withEffect( Eff.EitherEff )

  val io: Shell.Aux[IO, Vector[String], Int, Throwable] = withEffect( Eff.IOEff )

  enum IsSample:
    case Sample
    case Real

  sealed abstract class Eff[F[_], -E]( using val F: Monad[F] ):
    def raise[A]( e: E ): F[A]

  object Eff:
    object IdEff extends Eff[Id, Nothing]:
      def raise[A]( e: Nothing ): Id[A] = e
    object EitherEff extends Eff[Either[String, *], String]:
      override def raise[A]( e: String ): Either[String, A] = Left( e )
    object IOEff extends Eff[IO, Throwable]:
      override def raise[A]( e: Throwable ): IO[A] = IO.raiseError( e )
    case class SampleAware[F[_]: Monad, -E]( inner: Eff[F, E] ) extends Eff[Kleisli[F, IsSample, *], E]:
      override def raise[A]( e: E ): Kleisli[F, IsSample, A] = Kleisli.liftF( inner.raise( e ) )

  sealed trait Read[I]
  object Read:
    object All     extends Read[String]
    object Lines   extends Read[Vector[String]]
    object Trimmed extends Read[String]
