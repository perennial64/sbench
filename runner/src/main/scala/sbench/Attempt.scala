package sbench

import scala.util.Failure
import scala.util.Success
import scala.util.Try
import scala.util.control.NonFatal

/** Running code a user wrote, which may throw anything. */
private[sbench] object Attempt {

  /** Run `body`, keeping what it threw. Unlike `Try`, this keeps the errors a
    * user's code commonly causes and `Try` lets through: a stack overflow, and
    * an object that failed to initialize.
    */
  def apply[A](body: => A): Try[A] =
    try Success(body)
    catch {
      case error: StackOverflowError => Failure(error)
      case error: LinkageError => Failure(thrown(error))
      case NonFatal(error) => Failure(thrown(error))
    }

  /** What user code threw, out of whatever wraps it on the way: an initializer
    * error, the class error a later attempt gets in its place, or a failed
    * constructor call.
    */
  def thrown(error: Throwable): Throwable = {
    val wrapped = error match {
      case _: ExceptionInInitializerError | _: NoClassDefFoundError => true
      case _ => error.getClass.getName == "java.lang.reflect.InvocationTargetException"
    }

    if (wrapped && error.getCause != null) thrown(error.getCause) else error
  }
}
