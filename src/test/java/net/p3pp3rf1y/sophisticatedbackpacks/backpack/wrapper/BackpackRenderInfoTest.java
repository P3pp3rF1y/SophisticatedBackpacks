package net.p3pp3rf1y.sophisticatedbackpacks.backpack.wrapper;

import net.minecraft.SharedConstants;
import net.minecraft.core.RegistryAccess;
import net.minecraft.core.registries.BuiltInRegistries;
import net.minecraft.server.Bootstrap;
import net.minecraft.world.item.ItemStack;
import net.p3pp3rf1y.sophisticatedbackpacks.init.ModItems;
import net.p3pp3rf1y.sophisticatedbackpacks.upgrades.sleeping.SleepingUpgradeItem;
import net.p3pp3rf1y.sophisticatedcore.util.RegistryHelper;
import org.junit.jupiter.api.BeforeAll;
import org.junit.jupiter.api.Test;
import org.mockito.MockedStatic;

import java.util.List;
import java.util.Optional;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.mockito.Mockito.CALLS_REAL_METHODS;
import static org.mockito.Mockito.mockStatic;

class BackpackRenderInfoTest {
	@BeforeAll
	static void bootstrap() {
		SharedConstants.tryDetectVersion();
		Bootstrap.bootStrap();
	}

	@Test
	void deserializeFromPreservesCustomSleepingBagTint() {
		ItemStack source = new ItemStack(ModItems.BACKPACK);
		ItemStack destination = new ItemStack(ModItems.BACKPACK);
		BackpackRenderInfo sourceInfo = BackpackRenderInfo.fromPhysicalStack(source);
		BackpackRenderInfo destinationInfo = BackpackRenderInfo.fromPhysicalStack(destination);
		ItemStack upgrade = new ItemStack(ModItems.SLEEPING_UPGRADE);
		int tint = 0x112233;
		SleepingUpgradeItem.setColor(upgrade, tint);
		try (MockedStatic<RegistryHelper> registry = mockStatic(RegistryHelper.class, CALLS_REAL_METHODS)) {
			registry.when(RegistryHelper::getRegistryAccess).thenReturn(Optional.of(RegistryAccess.fromRegistryOfRegistries(BuiltInRegistries.REGISTRY)));
			sourceInfo.setUpgradeItems(List.of(upgrade));

			destinationInfo.deserializeFrom(sourceInfo.getNbt());

			assertEquals(tint, destinationInfo.getNbt().getInt("sleepingBagTint"));
			assertEquals(tint, BackpackRenderInfo.getSleepingBagColor(destination));
		}
	}
}
