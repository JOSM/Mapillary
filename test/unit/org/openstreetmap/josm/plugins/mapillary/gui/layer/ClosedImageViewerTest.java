// License: GPL. For details, see LICENSE file.
package org.openstreetmap.josm.plugins.mapillary.gui.layer;

import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;

import javax.swing.SwingUtilities;

import org.awaitility.Awaitility;
import org.awaitility.Durations;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.openstreetmap.josm.data.osm.DataSet;
import org.openstreetmap.josm.gui.MainApplication;
import org.openstreetmap.josm.gui.layer.OsmDataLayer;
import org.openstreetmap.josm.gui.layer.geoimage.ImageViewerDialog;
import org.openstreetmap.josm.plugins.mapillary.data.mapillary.MapillaryDownloader;
import org.openstreetmap.josm.plugins.mapillary.data.mapillary.MapillaryNode;
import org.openstreetmap.josm.plugins.mapillary.gui.layer.geoimage.MapillaryImageEntry;
import org.openstreetmap.josm.plugins.mapillary.testutils.annotations.GuiWorkersStopper;
import org.openstreetmap.josm.plugins.mapillary.testutils.annotations.MapillaryCaches;
import org.openstreetmap.josm.plugins.mapillary.testutils.annotations.MapillaryURLWireMock;
import org.openstreetmap.josm.testutils.annotations.HTTP;
import org.openstreetmap.josm.testutils.annotations.Main;
import org.openstreetmap.josm.testutils.annotations.Projection;

/**
 * Non-regression tests for #259: a closed image viewer was opened again when something finished loading
 */
@GuiWorkersStopper
@HTTP
@Main
@MapillaryCaches
@MapillaryURLWireMock
@Projection
class ClosedImageViewerTest {
    private MapillaryLayer layer;
    private MapillaryNode image;

    @BeforeEach
    void setUp() {
        // The image viewer needs a map
        MainApplication.getLayerManager().addLayer(new OsmDataLayer(new DataSet(), "ClosedImageViewerTest", null));
        this.layer = MapillaryLayer.getInstance();
        // The layer does not create the viewer in headless mode
        ImageViewerDialog.getInstance();
        this.image = MapillaryDownloader.downloadImages(135511895288847L).values().iterator().next().get(0);
    }

    private void openAndCloseViewer() {
        this.layer.setCurrentImage(this.image);
        assertTrue(ImageViewerDialog.getInstance().isDialogShowing());
        ImageViewerDialog.getInstance().hideDialog();
        assertFalse(ImageViewerDialog.getInstance().isDialogShowing());
    }

    @Test
    void testSequenceDownloaded() throws Exception {
        // This runs in one EDT event, so the viewer is always closed before the sequence is downloaded
        SwingUtilities.invokeAndWait(this::openAndCloseViewer);
        Awaitility.await().atMost(Durations.TEN_SECONDS).until(() -> this.layer.getImage().getSequence() != null);
        SwingUtilities.invokeAndWait(() -> assertFalse(ImageViewerDialog.getInstance().isDialogShowing()));
    }

    @Test
    void testImageReloaded() throws Exception {
        SwingUtilities.invokeAndWait(() -> {
            this.openAndCloseViewer();
            MapillaryImageEntry.getCachedEntry(this.image).reload();
            assertFalse(ImageViewerDialog.getInstance().isDialogShowing());
        });
    }
}
