package net.p3pp3rf1y.sophisticatedbackpacks.client.render;

import com.mojang.blaze3d.vertex.PoseStack;
import net.minecraft.client.resources.model.cuboid.ItemTransform;
import net.minecraft.client.resources.model.geometry.BakedQuad;
import net.minecraft.util.Mth;
import net.minecraft.world.phys.AABB;
import org.joml.Matrix4fc;
import org.joml.Vector3f;

import java.util.List;

final class BackpackGuiTransform {
	private BackpackGuiTransform() {
	}

	static ItemTransform fit(ItemTransform transform, List<BakedQuad> plainQuads, List<BakedQuad> sleepingBagQuads) {
		if (plainQuads.isEmpty() || sleepingBagQuads.isEmpty()) {
			return transform;
		}
		PoseStack.Pose guiPose = new PoseStack.Pose();
		transform.apply(false, guiPose);
		AABB plain = projectedBounds(plainQuads, guiPose.pose());
		AABB rolled = plain.minmax(projectedBounds(sleepingBagQuads, guiPose.pose()));
		double bottom = Math.max(-0.5, plain.minY);
		double top = Math.min(0.5, plain.maxY);
		if (top <= bottom || rolled.getYsize() <= 0 || rolled.getXsize() <= 0) {
			return transform;
		}

		float scale = (float) Math.min(1, Math.min((top - bottom) / rolled.getYsize(), 1 / rolled.getXsize()));
		double halfWidth = rolled.getXsize() * scale / 2;
		double center = Mth.clamp((plain.minX + plain.maxX) / 2, -0.5 + halfWidth, 0.5 - halfWidth);
		Vector3f translation = new Vector3f(transform.translation()).mul(scale).add((float) (center - (rolled.minX + rolled.maxX) * scale / 2),
				(float) (bottom - rolled.minY * scale), 0);
		return new ItemTransform(transform.rotation(), translation, new Vector3f(transform.scale()).mul(scale), transform.rightRotation());
	}

	private static AABB projectedBounds(Iterable<BakedQuad> quads, Matrix4fc transform) {
		AABB.Builder bounds = new AABB.Builder();
		Vector3f point = new Vector3f();
		for (BakedQuad quad : quads) {
			for (int vertex = 0; vertex < 4; vertex++) {
				bounds.include(point.set(quad.position(vertex)).mulPosition(transform));
			}
		}
		return bounds.build();
	}
}
