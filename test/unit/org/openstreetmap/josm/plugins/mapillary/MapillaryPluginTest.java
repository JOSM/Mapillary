// License: GPL. For details, see LICENSE file.
package org.openstreetmap.josm.plugins.mapillary;

import static org.junit.jupiter.api.Assertions.assertDoesNotThrow;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;

import java.io.ByteArrayInputStream;
import java.util.List;
import java.util.Objects;
import java.util.stream.Stream;

import javax.swing.JToggleButton;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.openstreetmap.josm.data.osm.DataSet;
import org.openstreetmap.josm.gui.MainApplication;
import org.openstreetmap.josm.gui.MapFrame;
import org.openstreetmap.josm.gui.dialogs.ToggleDialog;
import org.openstreetmap.josm.gui.layer.OsmDataLayer;
import org.openstreetmap.josm.plugins.PluginInformation;
import org.openstreetmap.josm.plugins.mapillary.gui.dialog.ImageNavigationDialog;
import org.openstreetmap.josm.plugins.mapillary.gui.dialog.MapillaryExpertFilterDialog;
import org.openstreetmap.josm.plugins.mapillary.gui.dialog.MapillaryFilterDialog;
import org.openstreetmap.josm.plugins.mapillary.gui.imageinfo.ImageInfoPanel;
import org.openstreetmap.josm.testutils.annotations.BasicPreferences;
import org.openstreetmap.josm.testutils.annotations.Main;
import org.openstreetmap.josm.testutils.annotations.Projection;

/**
 * Test class for {@link MapillaryPlugin}
 */
@BasicPreferences
@Main
@Projection
class MapillaryPluginTest {
    private OsmDataLayer layer;
    private MapillaryPlugin plugin;

    @BeforeEach
    void setUp() throws Exception {
        this.layer = new OsmDataLayer(new DataSet(), "MapillaryPluginTest", null);
        MainApplication.getLayerManager().addLayer(this.layer);
        this.plugin = new MapillaryPlugin(
            new PluginInformation(new ByteArrayInputStream(new byte[0]), "Mapillary", null));
        MainApplication.getMainPanel().addMapFrameListener(this.plugin);
    }

    @AfterEach
    void tearDown() {
        MainApplication.getMainPanel().removeMapFrameListener(this.plugin);
    }

    private static List<ToggleDialog> getDialogs(MapFrame map) {
        return Stream.of(MapillaryFilterDialog.class, MapillaryExpertFilterDialog.class, ImageInfoPanel.class,
            ImageNavigationDialog.class).<ToggleDialog>map(map::getToggleDialog).filter(Objects::nonNull).toList();
    }

    /**
     * The map frame has already destroyed its dialogs when the plugin is told that it was removed
     */
    @Test
    void testCloseMap() {
        assertEquals(4, getDialogs(MainApplication.getMap()).size());
        assertDoesNotThrow(() -> MainApplication.getLayerManager().removeLayer(this.layer));
        assertNull(MainApplication.getMap());

        // The dialogs must be available again with the next map
        MainApplication.getLayerManager().addLayer(new OsmDataLayer(new DataSet(), "MapillaryPluginTest 2", null));
        assertEquals(4, getDialogs(MainApplication.getMap()).size());
    }

    /**
     * Non-regression test for JOSM #23659: the buttons of the destroyed dialogs stayed in the toolbar
     */
    @Test
    void testUnloadPluginWithOpenMap() {
        final MapFrame map = MainApplication.getMap();
        final List<JToggleButton> buttons = getDialogs(map).stream().map(ToggleDialog::getButton).toList();
        assertEquals(4, buttons.size());
        buttons.forEach(button -> assertNotNull(button.getParent()));

        // This is what MapillaryPlugin#destroy does for the dialogs. The rest of it cannot be run here: the zoom action
        // is static, but the layer manager it listens to is replaced between tests.
        this.plugin.mapFrameInitialized(map, null);

        assertEquals(List.of(), getDialogs(map));
        buttons.forEach(button -> assertNull(button.getParent()));
        assertFalse(MainApplication.getLayerManager().getLayers().isEmpty());
    }
}
