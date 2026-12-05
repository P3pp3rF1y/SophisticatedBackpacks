package net.p3pp3rf1y.sophisticatedbackpacks.upgrades.sleeping;

import net.minecraft.network.chat.Component;
import net.minecraft.world.item.Item;
import net.minecraft.world.item.ItemStack;
import net.p3pp3rf1y.sophisticatedbackpacks.Config;
import net.p3pp3rf1y.sophisticatedbackpacks.backpack.wrapper.IBackpackWrapper;
import net.p3pp3rf1y.sophisticatedbackpacks.init.ModDataComponents;
import net.p3pp3rf1y.sophisticatedcore.api.IStorageWrapper;
import net.p3pp3rf1y.sophisticatedcore.common.gui.UpgradeSlotChangeResult;
import net.p3pp3rf1y.sophisticatedcore.upgrades.UpgradeGroup;
import net.p3pp3rf1y.sophisticatedcore.upgrades.UpgradeItemBase;
import net.p3pp3rf1y.sophisticatedcore.upgrades.UpgradeType;

import java.util.List;
import java.util.Set;

public class SleepingUpgradeItem extends UpgradeItemBase<SleepingUpgradeWrapper> {
	public static final int DEFAULT_COLOR = 0x6F8598;
	public static final UpgradeType<SleepingUpgradeWrapper> TYPE = new UpgradeType<>(SleepingUpgradeWrapper::new);
	public static final UpgradeGroup UPGRADE_GROUP = new UpgradeGroup("sleeping", "upgrade_group.sophisticatedbackpacks.sleeping");

	public SleepingUpgradeItem(Item.Properties properties) {
		super(Config.SERVER.maxUpgradesPerStorage, properties);
	}

	public static int getColor(ItemStack stack) {
		return stack.getOrDefault(ModDataComponents.SLEEPING_BAG_COLOR, DEFAULT_COLOR);
	}

	public static void setColor(ItemStack stack, int color) {
		stack.set(ModDataComponents.SLEEPING_BAG_COLOR, color & 0xFFFFFF);
	}

	@Override
	public UpgradeType<SleepingUpgradeWrapper> getType() {
		return TYPE;
	}

	@Override
	public UpgradeGroup getUpgradeGroup() {
		return UPGRADE_GROUP;
	}

	@Override
	public boolean isCompatibleWith(IStorageWrapper storageWrapper) {
		return storageWrapper instanceof IBackpackWrapper;
	}

	@Override
	public int getUpgradesInGroupPerStorage(String storageType) {
		return Math.min(1, super.getUpgradesInGroupPerStorage(storageType));
	}

	@Override
	public List<UpgradeConflictDefinition> getUpgradeConflicts() {
		return List.of();
	}

	@Override
	public UpgradeSlotChangeResult canRemoveUpgradeFrom(IStorageWrapper storageWrapper, boolean isClientSide) {
		return SleepingBagService.getUpgrade(storageWrapper).filter(SleepingUpgradeWrapper::isDeployed).map(wrapper -> UpgradeSlotChangeResult
				.fail(Component.translatable("sleeping.sophisticatedbackpacks.remove_deployed"), Set.<Integer>of(), Set.<Integer>of(), Set.<Integer>of()))
				.orElseGet(UpgradeSlotChangeResult::success);
	}

	@Override
	public UpgradeSlotChangeResult canSwapUpgradeFor(ItemStack upgradeStackToPut, int upgradeSlot, IStorageWrapper storageWrapper, boolean isClientSide) {
		UpgradeSlotChangeResult result = canRemoveUpgradeFrom(storageWrapper, isClientSide);
		return result.successful() ? super.canSwapUpgradeFor(upgradeStackToPut, upgradeSlot, storageWrapper, isClientSide) : result;
	}
}
