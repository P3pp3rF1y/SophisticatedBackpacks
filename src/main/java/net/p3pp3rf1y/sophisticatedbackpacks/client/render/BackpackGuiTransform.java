package net.p3pp3rf1y.sophisticatedbackpacks.client.render;

import com.mojang.blaze3d.vertex.PoseStack;
import net.minecraft.client.renderer.block.model.BakedQuad;
import net.minecraft.client.renderer.block.model.ItemTransform;
import net.minecraft.util.Mth;
import net.minecraft.world.phys.AABB;
import org.joml.Matrix4fc;
import org.joml.Vector3f;

import java.util.List;

final class BackpackGuiTransform {
	private BackpackGuiTransform() {
	}

	static ItemTransform fit(ItemTransform transform, List<BakedQuad> plainQuads, List<BakedQuad> sleepingQuads) {
		if (plainQuads.isEmpty() || sleepingQuads.isEmpty()) {
			return transform;
		}

		PoseStack guiPose = new PoseStack();
		transform.apply(false, guiPose);
		guiPose.translate(-0.5, -0.5, -0.5);
		AABB plain = projectedBounds(plainQuads, guiPose.last().pose());
		AABB rolled = plain.minmax(projectedBounds(sleepingQuads, guiPose.last().pose()));
		double bottom = Math.max(-0.5, plain.minY);
		double top = Math.min(0.5, plain.maxY);
		if (top <= bottom || rolled.getYsize() <= 0 || rolled.getXsize() <= 0) {
			return transform;
		}

		float scale = (float) Math.min(1, Math.min((top - bottom) / rolled.getYsize(), 1 / rolled.getXsize()));
		double halfWidth = rolled.getXsize() * scale / 2;
		double center = Mth.clamp((plain.minX + plain.maxX) / 2, -0.5 + halfWidth, 0.5 - halfWidth);
		Vector3f translation = new Vector3f(transform.translation).mul(scale).add((float) (center - (rolled.minX + rolled.maxX) * scale / 2),
				(float) (bottom - rolled.minY * scale), 0);
		return new ItemTransform(transform.rotation, translation, new Vector3f(transform.scale).mul(scale), transform.rightRotation);
	}

	private static AABB projectedBounds(Iterable<BakedQuad> quads, Matrix4fc transform) {
		Vector3f minimum = new Vector3f(Float.POSITIVE_INFINITY);
		Vector3f maximum = new Vector3f(Float.NEGATIVE_INFINITY);
		Vector3f point = new Vector3f();
		for (BakedQuad quad : quads) {
			int[] vertices = quad.getVertices();
			int stride = vertices.length / 4;
			for (int vertex = 0; vertex < vertices.length; vertex += stride) {
				point.set(Float.intBitsToFloat(vertices[vertex]), Float.intBitsToFloat(vertices[vertex + 1]), Float.intBitsToFloat(vertices[vertex + 2]))
						.mulPosition(transform);
				minimum.min(point);
				maximum.max(point);
			}
		}
		return minimum.isFinite() ? new AABB(minimum.x, minimum.y, minimum.z, maximum.x, maximum.y, maximum.z) : new AABB(0, 0, 0, 0, 0, 0);
	}
}
