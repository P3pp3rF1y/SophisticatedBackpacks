package net.p3pp3rf1y.sophisticatedbackpacks.client.render;

import com.mojang.blaze3d.vertex.PoseStack;
import net.minecraft.client.renderer.block.dispatch.ModelState;
import net.minecraft.client.resources.model.cuboid.ItemTransform;
import net.minecraft.client.resources.model.cuboid.ItemTransforms;
import net.minecraft.client.resources.model.geometry.BakedQuad;
import net.minecraft.client.resources.model.geometry.QuadCollection;
import net.minecraft.client.resources.model.sprite.Material;
import net.minecraft.core.Direction;
import net.neoforged.neoforge.fluids.FluidStackTemplate;
import net.p3pp3rf1y.sophisticatedbackpacks.client.render.BackpackBlockModel.BlockStateModel;
import net.p3pp3rf1y.sophisticatedbackpacks.client.render.BackpackBlockModel.ModelPart;
import net.p3pp3rf1y.sophisticatedcore.renderdata.RenderData;
import org.joml.Vector3f;
import org.joml.Vector3fc;
import org.junit.jupiter.api.Test;

import java.util.List;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.mock;

class BackpackGuiTransformTest {
	private static final float DELTA = 0.00001f;

	@Test
	void fitsRolledBackpackAtPlainBackpackBottomAndTop() {
		ItemTransform original = new ItemTransform(new Vector3f(), new Vector3f(0, 0.1f, 0), new Vector3f(0.9f), new Vector3f());
		BakedQuad body = rectangle(0.1f, 0, 0.9f, 0.8f);
		BakedQuad roll = rectangle(0, 0.8f, 1, 1.15f);

		ItemTransform fitted = BackpackGuiTransform.fit(original, List.of(body), List.of(roll));

		assertTrue(fitted.scale().x() < original.scale().x());
		assertEquals(fitted.scale().x(), fitted.scale().y(), DELTA);
		assertEquals(fitted.scale().x(), fitted.scale().z(), DELTA);
		assertEquals(project(original, body.position0()).y, project(fitted, body.position0()).y, DELTA);
		assertEquals(project(original, body.position2()).y, project(fitted, roll.position2()).y, DELTA);
		assertEquals(project(fitted, roll.position0()).x, -project(fitted, roll.position2()).x, DELTA);
		assertTrue(project(fitted, roll.position2()).x <= 0.5f);
	}

	@Test
	void measuresTheSameGeometryForEmptyAndFullAttachments() {
		BakedQuad fluid = rectangle(-0.2f, 0.2f, 0.2f, 0.6f);
		BakedQuad charge = rectangle(0.3f, 0.2f, 0.7f, 0.9f);
		BlockStateModel model = new BlockStateModel(Map.of(ModelPart.BASE, quads(rectangle(0.1f, 0, 0.9f, 0.8f)), ModelPart.STRAPS, QuadCollection.EMPTY,
				ModelPart.LEFT_TANK, QuadCollection.EMPTY, ModelPart.RIGHT_POUCH, QuadCollection.EMPTY, ModelPart.BATTERY, QuadCollection.EMPTY,
				ModelPart.LEFT_TANK_FLUID, quads(fluid), ModelPart.BATTERY_CHARGE, quads(charge)), mock(ModelState.class), ItemTransforms.NO_TRANSFORMS,
				mock(Material.Baked.class));
		model.tankLeft = true;
		model.battery = true;
		List<BakedQuad> empty = model.getGuiBodyEnvelope();
		model.leftTankRenderData = new RenderData.TankRenderData(mock(FluidStackTemplate.class), 1);
		model.batteryRenderData = new RenderData.BatteryRenderData(1);
		List<BakedQuad> full = model.getGuiBodyEnvelope();

		assertEquals(empty, full);
		assertTrue(empty.contains(fluid));
		assertTrue(empty.contains(charge));
	}

	private static QuadCollection quads(BakedQuad quad) {
		return new QuadCollection.Builder().addUnculledFace(quad).build();
	}

	private static BakedQuad rectangle(float minX, float minY, float maxX, float maxY) {
		return new BakedQuad(new Vector3f(minX, minY, 0.5f), new Vector3f(maxX, minY, 0.5f), new Vector3f(maxX, maxY, 0.5f), new Vector3f(minX, maxY, 0.5f), 0,
				0, 0, 0, Direction.SOUTH, mock(BakedQuad.MaterialInfo.class));
	}

	private static Vector3f project(ItemTransform transform, Vector3fc point) {
		PoseStack.Pose pose = new PoseStack.Pose();
		transform.apply(false, pose);
		return new Vector3f(point).mulPosition(pose.pose());
	}
}
