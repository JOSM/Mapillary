// License: GPL. For details, see LICENSE file.
package org.openstreetmap.josm.plugins.mapillary.io.export;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.awt.image.BufferedImage;
import java.io.ByteArrayOutputStream;
import java.io.IOException;
import java.util.concurrent.ArrayBlockingQueue;
import java.util.concurrent.ExecutorService;
import java.util.concurrent.Executors;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicInteger;

import javax.imageio.ImageIO;

import org.junit.jupiter.api.Test;
import org.openstreetmap.josm.TestUtils;
import org.openstreetmap.josm.data.cache.CacheEntry;
import org.openstreetmap.josm.data.cache.ICachedLoaderListener;
import org.openstreetmap.josm.data.osm.INode;
import org.openstreetmap.josm.plugins.mapillary.data.mapillary.MapillaryNode;
import org.openstreetmap.josm.testutils.annotations.BasicPreferences;

/**
 * Test class for {@link MapillaryExportDownloadThread}
 */
@BasicPreferences
class MapillaryExportDownloadThreadTest {
    /**
     * Images that finish loading at the same time must keep their own metadata
     */
    @Test
    void testImagesKeepTheirMetadata() throws IOException, ReflectiveOperationException, InterruptedException {
        final int images = 50;
        // Pause after adding an image, so that other threads get the chance to interfere
        final ArrayBlockingQueue<BufferedImage> queue = new ArrayBlockingQueue<>(images) {
            @Override
            public void put(BufferedImage image) throws InterruptedException {
                super.put(image);
                Thread.sleep(image.getWidth() % 5);
            }
        };
        final ArrayBlockingQueue<INode> queueImages = new ArrayBlockingQueue<>(images);
        final ExecutorService executor = Executors.newFixedThreadPool(4);
        for (int i = 1; i <= images; i++) {
            final MapillaryNode node = new MapillaryNode();
            node.setOsmId(i, 1);
            // The width identifies the image
            final ByteArrayOutputStream content = new ByteArrayOutputStream();
            ImageIO.write(new BufferedImage(i, 1, BufferedImage.TYPE_INT_RGB), "png", content);
            final CacheEntry entry = new CacheEntry(content.toByteArray());
            final MapillaryExportDownloadThread thread = new MapillaryExportDownloadThread(null, node, queue,
                queueImages);
            executor.execute(() -> thread.loadingFinished(entry, null, ICachedLoaderListener.LoadResult.SUCCESS));
        }
        executor.shutdown();
        assertTrue(executor.awaitTermination(10, TimeUnit.SECONDS));
        // No downloads were started, so undo the changes to the (static) count of running downloads
        ((AtomicInteger) TestUtils.getPrivateStaticField(MapillaryExportDownloadThread.class, "THREAD_COUNT"))
            .addAndGet(images);
        assertEquals(images, queue.size());
        for (int i = 0; i < images; i++) {
            assertEquals(queue.take().getWidth(), queueImages.take().getUniqueId());
        }
    }
}
