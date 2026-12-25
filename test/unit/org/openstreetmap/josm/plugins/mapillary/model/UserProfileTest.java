// License: GPL. For details, see LICENSE file.
package org.openstreetmap.josm.plugins.mapillary.model;

import static org.junit.jupiter.api.Assertions.assertSame;

import com.github.tomakehurst.wiremock.WireMockServer;
import com.github.tomakehurst.wiremock.client.WireMock;
import com.github.tomakehurst.wiremock.core.WireMockConfiguration;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.openstreetmap.josm.plugins.mapillary.spi.preferences.MapillaryConfig;
import org.openstreetmap.josm.plugins.mapillary.testutils.annotations.MapillaryCaches;
import org.openstreetmap.josm.plugins.mapillary.testutils.annotations.MapillaryURLWireMock;
import org.openstreetmap.josm.testutils.annotations.BasicPreferences;
import org.openstreetmap.josm.testutils.annotations.HTTP;

/**
 * Test class for {@link UserProfile}
 */
@BasicPreferences
@HTTP
@MapillaryCaches
class UserProfileTest {
    private WireMockServer server;

    @BeforeEach
    void setup() {
        this.server = new WireMockServer(WireMockConfiguration.options().dynamicPort());
        this.server.start();
        MapillaryConfig.setUrlsProvider(new MapillaryURLWireMock.WireMockServerMapillaryUrl(this.server.baseUrl()));
    }

    @AfterEach
    void tearDown() {
        MapillaryConfig.setUrlsProvider(new MapillaryURLWireMock.NullMapillaryUrl());
        this.server.stop();
    }

    /**
     * Non-regression test for #253: a failing user request was repeated for every image from that user
     */
    @Test
    void testFailedUserIsRequestedOnce() {
        final long id = 749232071163083L;
        this.server.stubFor(WireMock.get(WireMock.urlPathEqualTo("/api/v4/graph/" + id))
            .willReturn(WireMock.badRequest().withBody("{\"error\":{\"message\":\"Unsupported get request\"}}")));

        for (int i = 0; i < 3; i++) {
            assertSame(UserProfile.NONE, UserProfile.getUser(id));
        }

        this.server.verify(1, WireMock.getRequestedFor(WireMock.urlPathEqualTo("/api/v4/graph/" + id)));
    }
}
