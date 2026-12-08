package js7.data.execution.workflow.instructions

import java.time.DayOfWeek.FRIDAY
import java.time.{LocalDate, LocalTime}
import js7.base.problem.Checked.*
import js7.base.test.OurTestSuite
import js7.base.time.ScalaTime.*
import js7.base.time.TimestampForTests.ts
import js7.base.time.{AdmissionTimeScheme, RestrictedScheme, SchemeRestriction, Timestamp, WeekdayPeriod}
import js7.data.agent.AgentPath
import js7.data.controller.ControllerState
import js7.data.execution.workflow.instructions.ExecuteExecutor.orderIdToDate
import js7.data.execution.workflow.instructions.ExecuteExecutorTest.*
import js7.data.job.InternalExecutable
import js7.data.order.OrderEvent.{OrderAttachable, OrderMoved}
import js7.data.order.{Order, OrderId}
import js7.data.workflow.instructions.Execute
import js7.data.workflow.instructions.executable.WorkflowJob
import js7.data.workflow.position.Position
import js7.data.workflow.{Workflow, WorkflowPath}
import scala.collection.View

/**
  * @author Joacim Zschimmer
  */
final class ExecuteExecutorTest extends OurTestSuite:

  private lazy val engineState = ControllerState.forTest(
    orders = orders,
    workflows = Seq(workflow))

  private lazy val monthsEngineState = ControllerState.forTest(
    orders = monthsOrders,
    workflows = Seq(monthsWorkflow))

  "orderIdToDate" in:
    assert(orderIdToDate(OrderId("x")) == None)
    assert(orderIdToDate(OrderId("#no-date#")) == None)
    assert(orderIdToDate(OrderId("#2021-09-03")) == None)
    assert(orderIdToDate(OrderId("#2021-02-29#")) == None)
    assert(orderIdToDate(OrderId("#2021-13-13#")) == None)
    assert(orderIdToDate(OrderId("#2021-09-03#")) == Some(LocalDate.parse("2021-09-03")))
    assert(orderIdToDate(OrderId("#2021-09-03#xx")) == Some(LocalDate.parse("2021-09-03")))

  "No or non-skipped AdmissionTimeScheme" in:
    for position <- View(Position(0)/*no scheme*/, Position(1)/*not skipped*/) do
      val execute = workflow.instruction_[Execute](position).orThrow
      for order <- orders.filter(_.position == position) do
        assert(InstructionExecutor.testToEvents(order.id, engineState, now) ==
          Right((order.id <-: OrderAttachable(agentPath)) :: Nil))
        assert(InstructionExecutor.nextMove(order, engineState, Timestamp.now) ==
          Right(None))

  "skipIfNoAdmissionStartForOrderDay" - {
    val position = Position(2)
    val execute = workflow.instruction_[Execute](position).orThrow

    "OrderId date has admission time" in:
      for orderId <- View(OrderId("#2021-09-03#2-Fresh"), OrderId("#2021-09-03#2-Ready")) do
        val myEngineState = engineState.copy(
          idToOrder = engineState.idToOrder.updatedWith(orderId): maybeOrder =>
            Some(maybeOrder.get.withPosition(position)))
        assert:
          InstructionExecutor.testToEvents(orderId, myEngineState) ==
            Right:
              (orderId <-: OrderAttachable(agentPath)) :: Nil
        assert:
          InstructionExecutor.nextMove(myEngineState.idToOrder(orderId), myEngineState, Timestamp.now) ==
            Right(None)

    "OrderId date has no admission time" in:
      for orderId <- View(
        OrderId("#2021-09-02#2-Fresh"),
        OrderId("#2021-09-02#2-Ready"),
        OrderId("#2021-09-04#2-Ready"))
      do
        val myEngineState = engineState.copy(
          idToOrder = engineState.idToOrder.updatedWith(orderId): maybeOrder =>
            Some(maybeOrder.get.withPosition(position)))
        assert:
          InstructionExecutor.testToEvents(orderId, myEngineState) ==
            Right:
              (orderId <-: OrderMoved(position.increment, Some(OrderMoved.NoAdmissionPeriodStart)))
                :: Nil
        assert:
          InstructionExecutor.nextMove(myEngineState.idToOrder(orderId), myEngineState, Timestamp.now) ==
            Right(Some:
              OrderMoved(position.increment, reason = Some(OrderMoved.NoAdmissionPeriodStart)))

    "skipIfNoAdmissionStartForOrderDay with months restriction" - {
      val position = Position(0)

      "OrderId date has admission start in an allowed month" in:
        val orderId = OrderId("#2021-02-05#0-Ready")
        assert:
          InstructionExecutor.testToEvents(orderId, monthsEngineState) ==
            Right:
              (orderId <-: OrderAttachable(agentPath)) :: Nil
        assert:
          InstructionExecutor.nextMove(monthsEngineState.idToOrder(orderId), monthsEngineState, Timestamp.now) ==
            Right(None)

      "OrderId date has no admission start in a disallowed month or weekday" in:
        for orderId <- View(OrderId("#2021-09-03#0-Ready"), OrderId("#2021-02-04#0-Ready")) do
          assert:
            InstructionExecutor.testToEvents(orderId, monthsEngineState) ==
              Right:
                (orderId <-: OrderMoved(position.increment, Some(OrderMoved.NoAdmissionPeriodStart)))
                  :: Nil
          assert:
            InstructionExecutor.nextMove(monthsEngineState.idToOrder(orderId), monthsEngineState, Timestamp.now) ==
              Right(Some:
                OrderMoved(position.increment, reason = Some(OrderMoved.NoAdmissionPeriodStart)))
    }
  }


object ExecuteExecutorTest:

  private val now = ts"2026-01-21T12:00:00Z"

  private val admissionTimeScheme = AdmissionTimeScheme(Seq(
    WeekdayPeriod(FRIDAY, LocalTime.of(8, 0), 25.h)))

  private val agentPath = AgentPath("AGENT")

  private val workflow = Workflow(WorkflowPath("WORKFLOW") ~ "VERSION", Seq(
    /*0*/Execute(WorkflowJob(agentPath, InternalExecutable("?"))),
    /*1*/Execute(WorkflowJob(
      agentPath,
      InternalExecutable("?"),
      admissionTimeScheme = Some(admissionTimeScheme))),
    /*2*/Execute(WorkflowJob(
      agentPath,
      InternalExecutable("?"),
      admissionTimeScheme = Some(admissionTimeScheme),
      skipIfNoAdmissionStartForOrderDay = true))))

  private val monthsWorkflow = Workflow(WorkflowPath("MONTHS-WORKFLOW") ~ "VERSION", Seq(
    /*0*/Execute(WorkflowJob(
      agentPath,
      InternalExecutable("?"),
      admissionTimeScheme = Some(AdmissionTimeScheme(Seq(
        RestrictedScheme(
          Seq(WeekdayPeriod(FRIDAY, LocalTime.of(8, 0), 25.h)),
          SchemeRestriction.months(Set(2)).orThrow/*February*/)))),
      skipIfNoAdmissionStartForOrderDay = true))))

  private val monthsOrders = Seq(
    Order(OrderId("#2021-09-03#0-Ready"), monthsWorkflow.id /: Position(0), Order.Ready()),
    Order(OrderId("#2021-02-04#0-Ready"), monthsWorkflow.id /: Position(0), Order.Ready()),
    Order(OrderId("#2021-02-05#0-Ready"), monthsWorkflow.id /: Position(0), Order.Ready()))

  private val orders = Seq(
    Order(OrderId("#2021-09-03#0-Fresh"), workflow.id /: Position(0), Order.Fresh()),
    Order(OrderId("#2021-09-03#0-Ready"), workflow.id /: Position(0), Order.Ready()),
    Order(OrderId("#2021-09-02#0-Fresh"), workflow.id /: Position(0), Order.Fresh()),
    Order(OrderId("#2021-09-02#0-Ready"), workflow.id /: Position(0), Order.Ready()),

    Order(OrderId("#2021-09-03#1-Fresh"), workflow.id /: Position(1), Order.Fresh()),
    Order(OrderId("#2021-09-03#1-Ready"), workflow.id /: Position(1), Order.Ready()),
    Order(OrderId("#2021-09-02#1-Fresh"), workflow.id /: Position(1), Order.Fresh()),
    Order(OrderId("#2021-09-02#1-Ready"), workflow.id /: Position(1), Order.Ready()),

    Order(OrderId("#2021-09-03#2-Fresh"), workflow.id /: Position(2), Order.Fresh()),
    Order(OrderId("#2021-09-03#2-Ready"), workflow.id /: Position(2), Order.Ready()),
    Order(OrderId("#2021-09-02#2-Fresh"), workflow.id /: Position(2), Order.Fresh()),
    Order(OrderId("#2021-09-02#2-Ready"), workflow.id /: Position(2), Order.Ready()),

    Order(OrderId("#2021-09-04#2-Ready"), workflow.id /: Position(2), Order.Ready()))
