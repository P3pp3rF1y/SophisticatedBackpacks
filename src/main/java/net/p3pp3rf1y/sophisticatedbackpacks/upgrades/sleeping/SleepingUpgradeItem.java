package net.p3pp3rf1y.sophisticatedbackpacks.upgrades.sleeping;

import net.minecraft.nbt.NbtOps;
import net.minecraft.network.chat.Component;
import net.minecraft.world.item.ItemStack;
import net.p3pp3rf1y.sophisticatedbackpacks.Config;
import net.p3pp3rf1y.sophisticatedbackpacks.backpack.wrapper.IBackpackWrapper;
import net.p3pp3rf1y.sophisticatedcore.api.IStorageWrapper;
import net.p3pp3rf1y.sophisticatedcore.common.gui.UpgradeSlotChangeResult;
import net.p3pp3rf1y.sophisticatedcore.upgrades.UpgradeGroup;
import net.p3pp3rf1y.sophisticatedcore.upgrades.UpgradeItemBase;
import net.p3pp3rf1y.sophisticatedcore.upgrades.UpgradeType;
import net.p3pp3rf1y.sophisticatedcore.util.NBTHelper;

import java.util.List;
import java.util.Optional;
import java.util.Set;

public class SleepingUpgradeItem extends UpgradeItemBase<SleepingUpgradeWrapper> {
	public static final int DEFAULT_COLOR = 0x6F8598;
	public static final UpgradeType<SleepingUpgradeWrapper> TYPE = new UpgradeType<>(SleepingUpgradeWrapper::new);
	public static final UpgradeGroup UPGRADE_GROUP = new UpgradeGroup("sleeping", "upgrade_group.sophisticatedbackpacks.sleeping");
	private static final String COLOR_TAG = "sleepingBagColor";
	private static final String DEPLOYMENT_TAG = "sleepingBagDeployment";
	private static final String KEY_INTERACTION_TAG = "sleepingKeyInteraction";

	public SleepingUpgradeItem() {
		super(Config.SERVER.maxUpgradesPerStorage);
	}

	public static int getColor(ItemStack stack) {
		return getCustomColor(stack).orElse(DEFAULT_COLOR);
	}

	public static void setColor(ItemStack stack, int color) {
		NBTHelper.setInteger(stack, COLOR_TAG, color & 0xFFFFFF);
	}

	public static Optional<Integer> getCustomColor(ItemStack stack) {
		return NBTHelper.getInt(stack, COLOR_TAG);
	}

	public static boolean isDeployed(ItemStack stack) {
		return NBTHelper.hasTag(stack, DEPLOYMENT_TAG);
	}

	public static Optional<SleepingBagDeployment> getDeployment(ItemStack stack) {
		return NBTHelper.getCompound(stack, DEPLOYMENT_TAG).flatMap(tag -> SleepingBagDeployment.CODEC.parse(NbtOps.INSTANCE, tag).result());
	}

	public static boolean isKeyInteractionEnabled(ItemStack stack) {
		return NBTHelper.getBoolean(stack, KEY_INTERACTION_TAG).orElse(false);
	}

	static void setKeyInteractionEnabled(ItemStack stack, boolean enabled) {
		NBTHelper.setBoolean(stack, KEY_INTERACTION_TAG, enabled);
	}

	static void setDeployment(ItemStack stack, Optional<SleepingBagDeployment> deployment) {
		if (deployment.isPresent()) {
			SleepingBagDeployment.CODEC.encodeStart(NbtOps.INSTANCE, deployment.get()).result().ifPresent(tag -> stack.addTagElement(DEPLOYMENT_TAG, tag));
		} else {
			stack.removeTagKey(DEPLOYMENT_TAG);
		}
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
		return SleepingBagService.getUpgrade(storageWrapper).filter(SleepingUpgradeWrapper::isDeployed)
				.<UpgradeSlotChangeResult>map(
						wrapper -> new UpgradeSlotChangeResult.Fail(Component.translatable("sleeping.sophisticatedbackpacks.remove_deployed"), Set.of(),
								Set.of(), Set.of()))
				.orElseGet(UpgradeSlotChangeResult.Success::new);
	}

	@Override
	public UpgradeSlotChangeResult canSwapUpgradeFor(ItemStack upgradeStackToPut, int upgradeSlot, IStorageWrapper storageWrapper, boolean isClientSide) {
		UpgradeSlotChangeResult result = canRemoveUpgradeFrom(storageWrapper, isClientSide);
		return result.isSuccessful() ? super.canSwapUpgradeFor(upgradeStackToPut, upgradeSlot, storageWrapper, isClientSide) : result;
	}
}
