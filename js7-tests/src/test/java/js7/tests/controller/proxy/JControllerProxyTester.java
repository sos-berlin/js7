package js7.tests.controller.proxy;

import java.security.cert.X509Certificate;
import java.util.List;
import java.util.concurrent.CompletableFuture;
import java.util.concurrent.ExecutionException;
import java.util.concurrent.TimeoutException;
import js7.base.problem.Problem;
import js7.data.controller.ControllerCommand.NoOperation;
import js7.data.node.Js7ServerId;
import js7.data_for_java.auth.JAdmission;
import js7.data_for_java.auth.JHttpsConfig;
import js7.data_for_java.controller.JControllerCommand;
import js7.data_for_java.server.JServerCertificate;
import js7.proxy.data.event.ProxyEvent;
import js7.proxy.javaapi.JControllerApi;
import js7.proxy.javaapi.JControllerProxy;
import js7.proxy.javaapi.JProxyContext;
import js7.proxy.javaapi.eventbus.JStandardEventBus;
import static java.util.concurrent.TimeUnit.SECONDS;
import static js7.data_for_java.vavr.VavrUtils.await;
import static org.hamcrest.CoreMatchers.equalTo;
import static org.hamcrest.CoreMatchers.instanceOf;
import static org.hamcrest.MatcherAssert.assertThat;

/**
 * @author Joacim Zschimmer
 */
class JControllerProxyTester
{
    private final JControllerProxy proxy;
    private final JControllerApi api;

    private JControllerProxyTester(JControllerProxy proxy) {
        this.proxy = proxy;
        this.api = proxy.api();
    }

    private void test(List<String> itemJsons, List<String> manyItemJsons) throws Exception {
        testJsonCommand();
        testHttpGet();
        testHttpsCertificates();
        JControllerProxyRepoTester repoTester = new JControllerProxyRepoTester(proxy);
        repoTester.addTamperedItems(manyItemJsons);
        repoTester.addItems(itemJsons);
        repoTester.removeWorkflow();

        new JJobResourceTester(proxy).run();

        JControllerApiOrderTester apiOrderTester = new JControllerApiOrderTester(api);
        apiOrderTester.testCancelOrder();

        try (JControllerProxyEventBusOrderTester orderTester = new JControllerProxyEventBusOrderTester(proxy)) {
            orderTester.testRunOrders();
        }
        try (JControllerProxyAddOrderIdempotentlyTester orderTester = new JControllerProxyAddOrderIdempotentlyTester(proxy)) {
            orderTester.testRunOrders();
        }
    }

    private void testJsonCommand() throws ExecutionException, InterruptedException, TimeoutException {
        JControllerCommand command = JControllerCommand
            .fromJson("{ \"TYPE\": \"NoOperation\" }")
            .getOrElseThrow(Problem::toRuntimeException);
        assertThat(command.asScala(),instanceOf(NoOperation.class));
        assertThat(command, equalTo(
            JControllerCommand.apply(new NoOperation(scala.Option.empty()))));
        api.executeCommand(command)
            .get(99, SECONDS)
            .getOrElseThrow(Problem::toRuntimeException);
    }

    /** Checks the Java API of the HTTPS certificates.
     * The test environment gives the Controller a key store and a trust store, even when it
     * uses HTTP. */
    private void testHttpsCertificates() throws InterruptedException {
        List<JServerCertificate> certificates = awaitHttpsCertificates();
        assertThat(certificates.isEmpty(), equalTo(false));

        boolean primaryControllerHasServerCertificate = false;
        for (JServerCertificate o : certificates) {
            Js7ServerId serverId = o.serverId();
            X509Certificate certificate = o.certificate();
            assertThat(certificate.getNotAfter() != null, equalTo(true));
            // A Java enum, usable in a switch
            switch (o.role()) {
                case Server:
                    if (serverId.equals(Js7ServerId.primaryController)) {
                        primaryControllerHasServerCertificate = true;
                    }
                    break;
                case Client:
                case Trusted:
                    break;
            }
        }
        assertThat(primaryControllerHasServerCertificate, equalTo(true));
    }

    /** The Controller journals its certificates after start. */
    private List<JServerCertificate> awaitHttpsCertificates() throws InterruptedException {
        for (int i = 0; i < 100; i++) {
            List<JServerCertificate> certificates = proxy.httpsCertificates();
            if (!certificates.isEmpty()) {
                return certificates;
            }
            Thread.sleep(100);
        }
        return proxy.httpsCertificates();
    }

    private void testHttpGet() {
        String overview = await(api.httpGetJson("/controller/api"));
        assertThat(overview.contains("\"id\":\"Controller\""), equalTo(true));
    }

    static void run(List<JAdmission> admissions, JHttpsConfig httpsConfig,
        List<String> itemJsons, List<String> manyItemJsons, Runnable startController)
        throws Exception
    {
        try (JStandardEventBus<ProxyEvent> proxyEventBus = new JStandardEventBus<>(ProxyEvent.class)) {
            try (CouplingState couplingState = new CouplingState(proxyEventBus)) {
                try (JProxyContext context = JProxyContext.start(httpsConfig).get()) {
                    CompletableFuture<JControllerProxy> whenStarted = context
                        .newControllerApi(admissions)
                        .startProxy(proxyEventBus);

                    // Avoid deadlock while blocking for firstProblem but whenStarted failed
                    Object maybeProblem = CompletableFuture.anyOf(couplingState.firstProblem, whenStarted).get(99, SECONDS);
                    if (maybeProblem instanceof Problem problem) {
                        assertThat(problem.toString().contains("java.net.ConnectException: Connection refused"), equalTo(true));
                    }

                    startController.run();
                    JControllerProxy proxy = whenStarted.get(99, SECONDS);
                    try {
                        couplingState.coupled.get(99, SECONDS);
                        new JControllerProxyTester(proxy).test(itemJsons, manyItemJsons);
                        new JGlobalBoardTester(proxy).test();
                    } finally {
                        proxy.stop().get(99, SECONDS);
                    }
                }
            }
        }
    }
}
