package net.p3pp3rf1y.sophisticatedbackpacks.upgrades.sleeping;

import net.minecraft.SharedConstants;
import net.minecraft.core.BlockPos;
import net.minecraft.core.Direction;
import net.minecraft.core.GlobalPos;
import net.minecraft.core.component.DataComponentMap;
import net.minecraft.server.Bootstrap;
import net.minecraft.world.item.ItemStack;
import net.minecraft.world.level.Level;
import net.p3pp3rf1y.sophisticatedbackpacks.backpack.wrapper.IBackpackWrapper;
import net.p3pp3rf1y.sophisticatedbackpacks.init.ModDataComponents;
import net.p3pp3rf1y.sophisticatedbackpacks.init.ModItems;
import net.p3pp3rf1y.sophisticatedcore.upgrades.UpgradeHandler;
import org.junit.jupiter.api.BeforeAll;
import org.junit.jupiter.api.Test;

import java.util.List;
import java.util.Optional;
import java.util.UUID;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicReference;

import static org.junit.jupiter.api.Assertions.*;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

class SleepingUpgradeWrapperTest {
	@BeforeAll
	static void bootstrap() {
		SharedConstants.tryDetectVersion();
		Bootstrap.bootStrap();
		ModItems.SLEEPING_UPGRADE.get().builtInRegistryHolder().bindComponents(DataComponentMap.EMPTY);
	}

	@Test
	void setDeploymentPersistsLinkAndLocksRemovalIncludingSameItemSwap() {
		IBackpackWrapper backpack = mock(IBackpackWrapper.class);
		UpgradeHandler handler = mock(UpgradeHandler.class);
		when(backpack.getUpgradeHandler()).thenReturn(handler);
		ItemStack item = new ItemStack(ModItems.SLEEPING_UPGRADE.get());
		AtomicReference<ItemStack> saved = new AtomicReference<>(ItemStack.EMPTY);
		SleepingUpgradeWrapper upgrade = new SleepingUpgradeWrapper(backpack, item, stack -> saved.set(stack.copy()));
		when(handler.getTypeWrappers(SleepingUpgradeItem.TYPE)).thenReturn(List.of(upgrade));
		SleepingBagDeployment deployment = new SleepingBagDeployment(GlobalPos.of(Level.OVERWORLD, BlockPos.ZERO), BlockPos.ZERO.south(2), Direction.SOUTH,
				UUID.randomUUID());

		upgrade.setDeployment(Optional.of(deployment));

		assertEquals(Optional.of(deployment), upgrade.getDeployment());
		assertFalse(ModItems.SLEEPING_UPGRADE.get().canRemoveUpgradeFrom(backpack, false).successful());
		assertFalse(ModItems.SLEEPING_UPGRADE.get().canSwapUpgradeFor(new ItemStack(ModItems.SLEEPING_UPGRADE.get()), 0, backpack, false).successful());
		assertEquals(deployment, saved.get().get(ModDataComponents.SLEEPING_BAG_DEPLOYMENT));

		upgrade.setDeployment(Optional.empty());

		assertFalse(upgrade.isDeployed());
		assertTrue(ModItems.SLEEPING_UPGRADE.get().canRemoveUpgradeFrom(backpack, false).successful());
		assertFalse(saved.get().has(ModDataComponents.SLEEPING_BAG_DEPLOYMENT));
	}

	@Test
	void setEnabledLeavesUpgradeEnabledWithoutSaving() {
		ItemStack item = new ItemStack(ModItems.SLEEPING_UPGRADE.get());
		AtomicInteger saves = new AtomicInteger();
		IBackpackWrapper backpack = mock(IBackpackWrapper.class);
		SleepingUpgradeWrapper upgrade = new SleepingUpgradeWrapper(backpack, item, stack -> saves.incrementAndGet());

		upgrade.setEnabled(false);

		assertTrue(upgrade.isEnabled());
		assertFalse(upgrade.canBeDisabled());
		assertEquals(0, saves.get());
	}

	@Test
	void setKeyInteractionEnabledPersistsSetting() {
		ItemStack item = new ItemStack(ModItems.SLEEPING_UPGRADE.get());
		AtomicReference<ItemStack> saved = new AtomicReference<>(ItemStack.EMPTY);
		IBackpackWrapper backpack = mock(IBackpackWrapper.class);
		UpgradeHandler handler = mock(UpgradeHandler.class);
		when(backpack.getUpgradeHandler()).thenReturn(handler);
		SleepingUpgradeWrapper upgrade = new SleepingUpgradeWrapper(backpack, item, stack -> saved.set(stack.copy()));

		upgrade.setKeyInteractionEnabled(true);

		assertTrue(upgrade.isKeyInteractionEnabled());
		assertEquals(Boolean.TRUE, saved.get().get(ModDataComponents.SLEEPING_KEY_INTERACTION));
	}
}
