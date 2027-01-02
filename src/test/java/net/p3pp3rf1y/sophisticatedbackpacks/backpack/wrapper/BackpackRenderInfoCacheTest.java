package net.p3pp3rf1y.sophisticatedbackpacks.backpack.wrapper;

import com.electronwill.nightconfig.core.CommentedConfig;
import net.minecraft.SharedConstants;
import net.minecraft.nbt.CompoundTag;
import net.minecraft.server.Bootstrap;
import net.minecraft.world.item.ItemStack;
import net.minecraft.world.item.component.CustomData;
import net.neoforged.fml.config.IConfigSpec;
import net.neoforged.neoforge.common.ModConfigSpec;
import net.p3pp3rf1y.sophisticatedbackpacks.Config;
import net.p3pp3rf1y.sophisticatedbackpacks.init.ModItems;
import net.p3pp3rf1y.sophisticatedcore.init.ModCoreDataComponents;
import org.junit.jupiter.api.BeforeAll;
import org.junit.jupiter.api.Test;

import java.lang.reflect.Constructor;
import java.nio.file.Path;

import static org.junit.jupiter.api.Assertions.assertNotSame;
import static org.junit.jupiter.api.Assertions.assertSame;

class BackpackRenderInfoCacheTest {
	@BeforeAll
	static void setup() throws ReflectiveOperationException {
		SharedConstants.tryDetectVersion();
		Bootstrap.bootStrap();
		loadDefaultConfig(Config.SERVER_SPEC);
	}

	@Test
	void fromPhysicalStackReusesRenderInfoUntilTagChanges() {
		ItemStack backpack = new ItemStack(ModItems.BACKPACK.get());
		backpack.set(ModCoreDataComponents.RENDER_INFO_TAG, CustomData.of(new CompoundTag()));

		BackpackRenderInfo first = BackpackRenderInfo.fromPhysicalStack(backpack);
		BackpackRenderInfo second = BackpackRenderInfo.fromPhysicalStack(backpack);
		assertSame(first, second);

		backpack.set(ModCoreDataComponents.RENDER_INFO_TAG, CustomData.of(new CompoundTag()));
		BackpackRenderInfo updated = BackpackRenderInfo.fromPhysicalStack(backpack);
		assertNotSame(first, updated);
	}

	private static void loadDefaultConfig(ModConfigSpec spec) throws ReflectiveOperationException {
		if (spec.isLoaded()) {
			return;
		}
		CommentedConfig config = CommentedConfig.inMemory();
		spec.correct(config);
		Class<?> loadedClass = Class.forName("net.neoforged.fml.config.LoadedConfig");
		Constructor<?> constructor = loadedClass.getDeclaredConstructor(CommentedConfig.class, Path.class, net.neoforged.fml.config.ModConfig.class);
		constructor.setAccessible(true);
		spec.acceptConfig((IConfigSpec.ILoadedConfig) constructor.newInstance(config, null, null));
	}
}
